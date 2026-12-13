use std::collections::{BTreeSet, HashMap, HashSet};

use crate::dependency_graph::DependencyGraph;
use crate::ir::flat_program::{
    FlatArrayLoop, FlatBinding, FlatBlock, FlatEntrypoint, FlatFor, FlatFunction, FlatLambda,
    FlatMatch, FlatMatchArm, FlatOp, FlatOptionMap, FlatProgram,
};
use crate::ir::flat_transform::callees::collect_callees;
use crate::ir::flat_transform::freshener::Freshener;
use crate::ir::flat_type::IrModifier;
use crate::ir::function_id::FunctionId;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_block::IrBlock;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::value_id::{ValueId, ValueIdCounter};

pub struct InlineCandidate<'a> {
    pub function: &'a FlatFunction,
    pub call_sites: usize,
    pub size: usize,
}

pub fn inline_function_calls(
    program: FlatProgram,
    mut should_inline: impl FnMut(&InlineCandidate<'_>) -> bool,
) -> FlatProgram {
    let FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        mut value_ids,
    } = program;

    let mut graph: DependencyGraph<FunctionId> = DependencyGraph::new();
    for function in &functions {
        let mut callees = BTreeSet::new();
        collect_callees(&function.body, &lambdas, &mut BTreeSet::new(), &mut callees);
        graph.set_dependencies(function.function.id, callees);
    }

    let sccs = graph.sorted_sccs();
    let mut kept: HashSet<FunctionId> = sccs
        .iter()
        .filter(|scc| scc.len() > 1 || scc.iter().any(|name| graph.depends_on(name, name)))
        .flatten()
        .cloned()
        .collect();

    let mut call_sites: HashMap<FunctionId, usize> = HashMap::new();
    let bodies = functions
        .iter()
        .map(|function| &function.body)
        .chain(lambdas.iter().map(|lambda| &lambda.body))
        .chain(entrypoints.iter().map(|entrypoint| &entrypoint.body));
    for body in bodies {
        body.for_each_block(&mut |block| {
            for binding in &block.bindings {
                if let FlatOp::Call(function, _) = &binding.op {
                    *call_sites.entry(*function).or_default() += 1;
                }
            }
        });
    }

    let order: Vec<FunctionId> = functions.iter().map(|f| f.function.id).collect();
    let mut decls: HashMap<FunctionId, FlatFunction> =
        functions.into_iter().map(|f| (f.function.id, f)).collect();

    let mut renames = HashMap::new();

    for id in sccs.into_iter().flatten() {
        let Some(decl) = decls.remove(&id) else {
            continue;
        };
        let mut inliner = Inliner {
            decls: &decls,
            kept: &kept,
            modifier: decl.modifier,
            value_ids: &mut value_ids,
            renames: &mut renames,
        };
        let decl = FlatFunction {
            body: inliner.block(decl.body),
            ..decl
        };
        if !kept.contains(&id) {
            let mut size = 0;
            decl.body.for_each_block(&mut |block| {
                size += block
                    .bindings
                    .iter()
                    .filter(|binding| {
                        !matches!(
                            binding.op,
                            FlatOp::Data(
                                IrDataOp::StringLiteral(_)
                                    | IrDataOp::IntLiteral(_)
                                    | IrDataOp::FloatLiteral(_)
                                    | IrDataOp::BoolLiteral(_)
                            )
                        )
                    })
                    .count();
            });
            let candidate = InlineCandidate {
                function: &decl,
                call_sites: call_sites.get(&id).copied().unwrap_or(0),
                size,
            };
            if !should_inline(&candidate) {
                kept.insert(id);
            }
        }
        decls.insert(id, decl);
    }

    let lambdas: Vec<FlatLambda> = lambdas
        .into_iter()
        .map(|lambda| {
            let mut inliner = Inliner {
                decls: &decls,
                kept: &kept,
                modifier: lambda.modifier,
                value_ids: &mut value_ids,
                renames: &mut renames,
            };
            FlatLambda {
                body: inliner.block(lambda.body),
                ..lambda
            }
        })
        .collect();

    let entrypoints: Vec<FlatEntrypoint> = entrypoints
        .into_iter()
        .map(|entrypoint| {
            let mut inliner = Inliner {
                decls: &decls,
                kept: &kept,
                modifier: entrypoint.modifier,
                value_ids: &mut value_ids,
                renames: &mut renames,
            };
            FlatEntrypoint {
                body: inliner.block(entrypoint.body),
                ..entrypoint
            }
        })
        .collect();

    let mut called = BTreeSet::new();
    let bodies = lambdas
        .iter()
        .map(|lambda| &lambda.body)
        .chain(entrypoints.iter().map(|entrypoint| &entrypoint.body))
        .chain(kept.iter().map(|id| &decls[id].body));
    for body in bodies {
        collect_callees(body, &lambdas, &mut BTreeSet::new(), &mut called);
    }
    let mut pending: Vec<FunctionId> = called.iter().copied().collect();
    while let Some(id) = pending.pop() {
        let mut callees = BTreeSet::new();
        collect_callees(
            &decls[&id].body,
            &lambdas,
            &mut BTreeSet::new(),
            &mut callees,
        );
        for callee in callees {
            if called.insert(callee) {
                pending.push(callee);
            }
        }
    }

    let functions = order
        .into_iter()
        .map(|id| decls.remove(&id).expect("each function is declared once"))
        .filter(|decl| kept.contains(&decl.function.id) || called.contains(&decl.function.id))
        .collect();

    FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        value_ids,
    }
}

struct Inliner<'a> {
    decls: &'a HashMap<FunctionId, FlatFunction>,
    kept: &'a HashSet<FunctionId>,
    modifier: IrModifier,
    value_ids: &'a mut ValueIdCounter,
    renames: &'a mut HashMap<ValueId, ValueId>,
}

impl<'a> Inliner<'a> {
    fn rename(&self, name: ValueId) -> ValueId {
        self.renames.get(&name).copied().unwrap_or(name)
    }

    fn inlined(&self, function: FunctionId) -> Option<&'a FlatFunction> {
        let decls = self.decls;
        decls.get(&function).filter(|decl| {
            !self.kept.contains(&function)
                && (self.modifier == IrModifier::State || decl.modifier != IrModifier::State)
        })
    }

    fn freshener(&mut self, decl: &FlatFunction, args: Vec<ValueId>) -> Freshener<'_> {
        assert_eq!(
            args.len(),
            decl.parameters.len(),
            "call to {:?} supplies one argument per parameter",
            decl.function
        );
        let arguments = decl
            .parameters
            .iter()
            .zip(args)
            .map(|(param, arg)| (param.binder.var, arg))
            .collect();
        Freshener::new(self.value_ids, arguments)
    }

    fn block(&mut self, block: FlatBlock) -> FlatBlock {
        let mut bindings = Vec::with_capacity(block.bindings.len());
        for binding in block.bindings {
            self.binding(binding, &mut bindings);
        }
        IrBlock {
            bindings,
            result: self.rename(block.result),
        }
    }

    fn binding(&mut self, binding: FlatBinding, out: &mut Vec<FlatBinding>) {
        let IrBinding { binder, mut op } = binding;
        op.for_each_operand_mut(&mut |operand| *operand = self.rename(*operand));
        let op = match op {
            FlatOp::Call(function, args) => match self.inlined(function) {
                Some(decl) => {
                    let body = self.freshener(decl, args).freshen_block(&decl.body);
                    out.extend(body.bindings);
                    self.renames.insert(binder.var, body.result);
                    return;
                }
                None => FlatOp::Call(function, args),
            },
            FlatOp::Match(match_) => FlatOp::Match(FlatMatch {
                subject: match_.subject,
                arms: match_
                    .arms
                    .into_iter()
                    .map(|arm| FlatMatchArm {
                        pattern: arm.pattern,
                        body: self.block(arm.body),
                    })
                    .collect(),
            }),
            FlatOp::HtmlFor(FlatFor {
                var,
                array,
                key,
                body,
            }) => FlatOp::HtmlFor(FlatFor {
                var,
                array,
                key,
                body: self.block(body),
            }),
            FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body,
            }) => FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body: self.block(body),
            }),
            FlatOp::OptionMap(FlatOptionMap {
                kind,
                var,
                option,
                body,
            }) => FlatOp::OptionMap(FlatOptionMap {
                kind,
                var,
                option,
                body: self.block(body),
            }),
            FlatOp::Cell(initial) => FlatOp::Cell(self.block(initial)),
            op => op,
        };
        out.push(IrBinding { binder, op });
    }
}

#[cfg(test)]
mod tests {

    use super::*;
    use crate::hop::typing::{ComparableType, NumericType, Ty};
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_program_generator::{random_entrypoint_args, random_program};
    use crate::ir::flat_type::FlatType;
    use crate::ir::flat_type::IrModifier;
    use crate::ir::flat_typecheck;
    use crate::ir::runtime::EvalError;
    use crate::ir::runtime::flat_evaluator::evaluate_entrypoint;
    use expect_test::{Expect, expect};

    #[test]
    fn fuzz_random_programs_evaluate_identically_after_inlining() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            let entrypoint_args = random_entrypoint_args(&program, u)?;

            let before_program = program.clone();
            let before: Vec<Option<String>> = entrypoint_args
                .iter()
                .map(|(entrypoint, args)| {
                    match evaluate_entrypoint(&program, *entrypoint, args.clone()) {
                        Ok(output) => Some(output),
                        Err(
                            EvalError::CallDepthLimit { .. }
                            | EvalError::OpCountLimit { .. }
                            | EvalError::HtmlSizeLimit { .. }
                            | EvalError::StringLengthLimit { .. }
                            | EvalError::ArrayLengthLimit { .. },
                        ) => None,
                        Err(error) => panic!("{error}"),
                    }
                })
                .collect();

            let all = inline_function_calls(before_program.clone(), |_| true);
            let some = inline_function_calls(before_program.clone(), |_| {
                u.arbitrary().unwrap_or_default()
            });
            for program in [all, some] {
                flat_typecheck::typecheck(&program).unwrap();

                for ((entrypoint, args), before) in entrypoint_args.iter().zip(&before) {
                    // An entrypoint that hit a limit has no output to preserve.
                    let Some(before) = before else {
                        continue;
                    };
                    let after = evaluate_entrypoint(&program, *entrypoint, args.clone()).unwrap();
                    assert_eq!(
                        before, &after,
                        "entrypoint {entrypoint}\n-- before --\n{before_program}\n-- after --\n{program}"
                    );
                }
            }
            Ok(())
        });
    }

    fn check(
        program: FlatProgram,
        inlines: impl FnMut(&InlineCandidate<'_>) -> bool,
        expected: Expect,
    ) {
        let before = program.to_string();
        let after = inline_function_calls(program, inlines).to_string();
        expected.assert_eq(&format!("-- before --\n{before}\n-- after --\n{after}"));
    }

    #[test]
    fn should_inline_only_the_functions_the_callback_accepts() {
        check(
            FlatProgramBuilder::new()
                .function("AddOne", [("x", Ty::Int)], Ty::Int, |t| {
                    t.add(NumericType::Int, t.param("x"), t.int(1))
                })
                .function("AddTwo", [("x", Ty::Int)], Ty::Int, |t| {
                    let one = t.add(NumericType::Int, t.param("x"), t.int(1));
                    t.add(NumericType::Int, one, t.int(1))
                })
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    let n = t.param("n");
                    let sum = t.add(
                        NumericType::Int,
                        t.call("AddOne", [n]),
                        t.call("AddTwo", [n]),
                    );
                    t.escape(t.int_to_string(sum))
                })
                .build()
                .unwrap(),
            |candidate| candidate.size <= 1,
            expect![[r#"
                -- before --
                fn AddOne@f0(
                  x@v0: Int,
                ) -> Int {
                  let v1: Int = 1
                  let v2: Int = int_add(v0, v1)
                  v2
                }
                fn AddTwo@f1(
                  x@v3: Int,
                ) -> Int {
                  let v4: Int = 1
                  let v5: Int = int_add(v3, v4)
                  let v6: Int = 1
                  let v7: Int = int_add(v5, v6)
                  v7
                }
                entrypoint Test@e0(
                  n@v8: Int,
                ) -> Html {
                  let v9: Int = f0(v8)
                  let v10: Int = f1(v8)
                  let v11: Int = int_add(v9, v10)
                  let v12: String = int_to_string(v11)
                  let v13: Html = escape(v12)
                  v13
                }

                -- after --
                fn AddTwo@f1(
                  x@v3: Int,
                ) -> Int {
                  let v4: Int = 1
                  let v5: Int = int_add(v3, v4)
                  let v6: Int = 1
                  let v7: Int = int_add(v5, v6)
                  v7
                }
                entrypoint Test@e0(
                  n@v8: Int,
                ) -> Html {
                  let v14: Int = 1
                  let v15: Int = int_add(v8, v14)
                  let v10: Int = f1(v8)
                  let v11: Int = int_add(v15, v10)
                  let v12: String = int_to_string(v11)
                  let v13: Html = escape(v12)
                  v13
                }
        "#]],
        );
    }

    #[test]
    fn should_keep_a_function_that_gives_html_with_the_js_policy() {
        check(
            FlatProgramBuilder::new()
                .function(
                    "Choose",
                    [("on", Ty::Bool), ("yes", Ty::Html), ("no", Ty::Html)],
                    Ty::Html,
                    |t| {
                        t.match_(t.param("on"), |m| {
                            m.arm(Pat::True, |t, _| t.param("yes"));
                            m.arm(Pat::False, |t, _| t.param("no"));
                        })
                    },
                )
                .entrypoint("Test", [("on", Ty::Bool)], |t| {
                    t.call("Choose", [t.param("on"), t.text("yes"), t.text("no")])
                })
                .build()
                .unwrap(),
            crate::ir::flat_to_js::should_inline,
            expect![[r#"
                -- before --
                fn Choose@f0(
                  on@v0: Bool,
                  yes@v1: Html,
                  no@v2: Html,
                ) -> Html {
                  let v3: Html = match v0 {
                    true => {
                      v1
                    }
                    false => {
                      v2
                    }
                  }
                  v3
                }
                entrypoint Test@e0(
                  on@v4: Bool,
                ) -> Html {
                  let v5: Html = text("yes")
                  let v6: Html = text("no")
                  let v7: Html = f0(v4, v5, v6)
                  v7
                }

                -- after --
                fn Choose@f0(
                  on@v0: Bool,
                  yes@v1: Html,
                  no@v2: Html,
                ) -> Html {
                  let v3: Html = match v0 {
                    true => {
                      v1
                    }
                    false => {
                      v2
                    }
                  }
                  v3
                }
                entrypoint Test@e0(
                  on@v4: Bool,
                ) -> Html {
                  let v5: Html = text("yes")
                  let v6: Html = text("no")
                  let v7: Html = f0(v4, v5, v6)
                  v7
                }
            "#]],
        );
    }

    #[test]
    fn should_inline_a_call_that_passes_a_closure_and_keep_the_lambdas_of_the_callee() {
        check(
            FlatProgramBuilder::new()
                .function(
                    "Twice",
                    [("f", Ty::function([Ty::Int], Ty::Int)), ("x", Ty::Int)],
                    Ty::Int,
                    |t| {
                        let f = t.param("f");
                        let again = t.lambda([FlatType::INT], |t, params| t.apply(f, [params[0]]));
                        t.apply(again, [t.apply(f, [t.param("x")])])
                    },
                )
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    let n = t.param("n");
                    let add = t.lambda([FlatType::INT], |t, params| {
                        t.add(NumericType::Int, params[0], n)
                    });
                    let twice = t.call("Twice", [add, t.int(1)]);
                    t.escape(t.int_to_string(twice))
                })
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn Twice@f0(
                  f@v0: Fn[Int, Int],
                  x@v1: Int,
                ) -> Int {
                  let v5: Fn[Int, Int] = l0[v0]
                  let v6: Int = v0(v1)
                  let v7: Int = v5(v6)
                  v7
                }
                lambda l0[
                  v4: Fn[Int, Int],
                ](
                  v2: Int,
                ) -> Int {
                  let v3: Int = v4(v2)
                  v3
                }
                lambda l1[
                  v11: Int,
                ](
                  v9: Int,
                ) -> Int {
                  let v10: Int = int_add(v9, v11)
                  v10
                }
                entrypoint Test@e0(
                  n@v8: Int,
                ) -> Html {
                  let v12: Fn[Int, Int] = l1[v8]
                  let v13: Int = 1
                  let v14: Int = f0(v12, v13)
                  let v15: String = int_to_string(v14)
                  let v16: Html = escape(v15)
                  v16
                }

                -- after --
                lambda l0[
                  v4: Fn[Int, Int],
                ](
                  v2: Int,
                ) -> Int {
                  let v3: Int = v4(v2)
                  v3
                }
                lambda l1[
                  v11: Int,
                ](
                  v9: Int,
                ) -> Int {
                  let v10: Int = int_add(v9, v11)
                  v10
                }
                entrypoint Test@e0(
                  n@v8: Int,
                ) -> Html {
                  let v12: Fn[Int, Int] = l1[v8]
                  let v13: Int = 1
                  let v17: Fn[Int, Int] = l0[v12]
                  let v18: Int = v12(v13)
                  let v19: Int = v17(v18)
                  let v15: String = int_to_string(v19)
                  let v16: Html = escape(v15)
                  v16
                }
            "#]],
        );
    }

    #[test]
    fn should_inline_a_call_and_read_the_argument_where_the_parameter_was_read() {
        check(
            FlatProgramBuilder::new()
                .function("double", [("x", Ty::Int)], Ty::Int, |t| {
                    t.add(NumericType::Int, t.param("x"), t.param("x"))
                })
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    t.escape(t.int_to_string(t.call("double", [t.param("n")])))
                })
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn double@f0(
                  x@v0: Int,
                ) -> Int {
                  let v1: Int = int_add(v0, v0)
                  v1
                }
                entrypoint Test@e0(
                  n@v2: Int,
                ) -> Html {
                  let v3: Int = f0(v2)
                  let v4: String = int_to_string(v3)
                  let v5: Html = escape(v4)
                  v5
                }

                -- after --
                entrypoint Test@e0(
                  n@v2: Int,
                ) -> Html {
                  let v6: Int = int_add(v2, v2)
                  let v4: String = int_to_string(v6)
                  let v5: Html = escape(v4)
                  v5
                }
            "#]],
        );
    }

    #[test]
    fn should_inline_callees_before_their_callers() {
        check(
            FlatProgramBuilder::new()
                .function("inner", [("x", Ty::Int)], Ty::Int, |t| {
                    t.add(NumericType::Int, t.param("x"), t.int(1))
                })
                .function("outer", [("y", Ty::Int)], Ty::Int, |t| {
                    t.mul(NumericType::Int, t.call("inner", [t.param("y")]), t.int(2))
                })
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    t.escape(t.int_to_string(t.call("outer", [t.param("n")])))
                })
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn inner@f0(
                  x@v0: Int,
                ) -> Int {
                  let v1: Int = 1
                  let v2: Int = int_add(v0, v1)
                  v2
                }
                fn outer@f1(
                  y@v3: Int,
                ) -> Int {
                  let v4: Int = f0(v3)
                  let v5: Int = 2
                  let v6: Int = int_mul(v4, v5)
                  v6
                }
                entrypoint Test@e0(
                  n@v7: Int,
                ) -> Html {
                  let v8: Int = f1(v7)
                  let v9: String = int_to_string(v8)
                  let v10: Html = escape(v9)
                  v10
                }

                -- after --
                entrypoint Test@e0(
                  n@v7: Int,
                ) -> Html {
                  let v13: Int = 1
                  let v14: Int = int_add(v7, v13)
                  let v15: Int = 2
                  let v16: Int = int_mul(v14, v15)
                  let v9: String = int_to_string(v16)
                  let v10: Html = escape(v9)
                  v10
                }
            "#]],
        );
    }

    #[test]
    fn should_give_each_copy_of_a_loop_fresh_names() {
        check(
            FlatProgramBuilder::new()
                .function("list", [("items", Ty::array(Ty::String))], Ty::Html, |t| {
                    t.html_for(t.param("items"), |t, item| {
                        t.element("li", [], Some(t.escape(item)))
                    })
                })
                .entrypoint(
                    "Test",
                    [("a", Ty::array(Ty::String)), ("b", Ty::array(Ty::String))],
                    |t| {
                        t.html_concat([
                            t.call("list", vec![t.param("a")]),
                            t.call("list", vec![t.param("b")]),
                        ])
                    },
                )
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn list@f0(
                  items@v0: Array[String],
                ) -> Html {
                  let v4: Html = for v1: String in v0 {
                    let v2: Html = escape(v1)
                    let v3: Html = element("li", {}, v2)
                    v3
                  }
                  v4
                }
                entrypoint Test@e0(
                  a@v5: Array[String],
                  b@v6: Array[String],
                ) -> Html {
                  let v7: Html = f0(v5)
                  let v8: Html = f0(v6)
                  let v9: Html = concat(v7, v8)
                  v9
                }

                -- after --
                entrypoint Test@e0(
                  a@v5: Array[String],
                  b@v6: Array[String],
                ) -> Html {
                  let v13: Html = for v10: String in v5 {
                    let v11: Html = escape(v10)
                    let v12: Html = element("li", {}, v11)
                    v12
                  }
                  let v17: Html = for v14: String in v6 {
                    let v15: Html = escape(v14)
                    let v16: Html = element("li", {}, v15)
                    v16
                  }
                  let v9: Html = concat(v13, v17)
                  v9
                }
            "#]],
        );
    }

    #[test]
    fn should_keep_a_call_of_a_function_with_state_in_a_body_without_state() {
        check(
            FlatProgramBuilder::new()
                .state_function("Counter", [], Ty::Html, |t| {
                    t.escape(t.int_to_string(t.tuple_index(t.cell(|t| t.int(0)), 0)))
                })
                .function("Pair", [], Ty::Html, |t| {
                    t.html_concat([t.call("Counter", []), t.call("Counter", [])])
                })
                .entrypoint("Plain", [], |t| t.call("Pair", []))
                .state_entrypoint("Stateful", [], |t| t.call("Counter", []))
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                state fn Counter@f0() -> Html {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  v4
                }
                fn Pair@f1() -> Html {
                  let v5: Html = f0()
                  let v6: Html = f0()
                  let v7: Html = concat(v5, v6)
                  v7
                }
                entrypoint Plain@e0() -> Html {
                  let v8: Html = f1()
                  v8
                }
                state entrypoint Stateful@e1() -> Html {
                  let v9: Html = f0()
                  v9
                }

                -- after --
                state fn Counter@f0() -> Html {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  v4
                }
                entrypoint Plain@e0() -> Html {
                  let v10: Html = f0()
                  let v11: Html = f0()
                  let v12: Html = concat(v10, v11)
                  v12
                }
                state entrypoint Stateful@e1() -> Html {
                  let v14: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v13: Int = 0
                    v13
                  }
                  let v15: Int = tuple_index(v14, 0)
                  let v16: String = int_to_string(v15)
                  let v17: Html = escape(v16)
                  v17
                }
            "#]],
        );
    }

    #[test]
    fn should_give_each_copy_of_a_cell_a_fresh_cell_that_its_updates_update() {
        check(
            FlatProgramBuilder::new()
                .state_function("counter", [], Ty::Html, |t| {
                    let n = t.cell(|t| t.int(0));
                    let count = t.tuple_index(n, 0);
                    let bump = t.event_handler(|t| {
                        let incr = t.lambda([FlatType::INT], |t, params| {
                            t.add(NumericType::Int, params[0], t.int(1))
                        });
                        t.apply(t.tuple_index(n, 1), [incr])
                    });
                    t.element_on_click("button", [], bump, Some(t.escape(t.int_to_string(count))))
                })
                .state_entrypoint("Test", [], |t| {
                    t.html_concat([t.call("counter", []), t.call("counter", [])])
                })
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                state fn counter@f0() -> Html {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v11: MutFn[ClickEvent, Tuple[]] = l1[v1]
                  let v12: String = int_to_string(v2)
                  let v13: Html = escape(v12)
                  let v14: Html = element("button", {}, v13) on_click v11
                  v14
                }
                lambda l0[](
                  v4: Int,
                ) -> Int {
                  let v5: Int = 1
                  let v6: Int = int_add(v4, v5)
                  v6
                }
                mut lambda l1[
                  v10: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ](
                  v3: ClickEvent,
                ) -> Tuple[] {
                  let v7: Fn[Int, Int] = l0[]
                  let v8: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v10, 1)
                  let v9: Tuple[] = v8(v7)
                  v9
                }
                state entrypoint Test@e0() -> Html {
                  let v15: Html = f0()
                  let v16: Html = f0()
                  let v17: Html = concat(v15, v16)
                  v17
                }

                -- after --
                lambda l0[](
                  v4: Int,
                ) -> Int {
                  let v5: Int = 1
                  let v6: Int = int_add(v4, v5)
                  v6
                }
                mut lambda l1[
                  v10: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ](
                  v3: ClickEvent,
                ) -> Tuple[] {
                  let v7: Fn[Int, Int] = l0[]
                  let v8: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v10, 1)
                  let v9: Tuple[] = v8(v7)
                  v9
                }
                state entrypoint Test@e0() -> Html {
                  let v19: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v18: Int = 0
                    v18
                  }
                  let v20: Int = tuple_index(v19, 0)
                  let v21: MutFn[ClickEvent, Tuple[]] = l1[v19]
                  let v22: String = int_to_string(v20)
                  let v23: Html = escape(v22)
                  let v24: Html = element("button", {}, v23) on_click v21
                  let v26: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v25: Int = 0
                    v25
                  }
                  let v27: Int = tuple_index(v26, 0)
                  let v28: MutFn[ClickEvent, Tuple[]] = l1[v26]
                  let v29: String = int_to_string(v27)
                  let v30: Html = escape(v29)
                  let v31: Html = element("button", {}, v30) on_click v28
                  let v17: Html = concat(v24, v31)
                  v17
                }
            "#]],
        );
    }

    #[test]
    fn should_inline_a_function_that_mutates_into_a_handler() {
        check(
            FlatProgramBuilder::new()
                .mut_function(
                    "both",
                    [
                        ("first", Ty::mut_function([], Ty::tuple([]))),
                        ("second", Ty::mut_function([], Ty::tuple([]))),
                    ],
                    Ty::tuple([]),
                    |t| {
                        t.apply(t.param("first"), []);
                        t.apply(t.param("second"), [])
                    },
                )
                .state_entrypoint("Test", [], |t| {
                    let count = t.cell(|t| t.int(0));
                    let on = t.cell(|t| t.bool(false));
                    let n = t.tuple_index(count, 0);
                    let both = t.event_handler(|t| {
                        let bump = t.mut_lambda([], |t, _| {
                            let incr = t.lambda([FlatType::INT], |t, params| {
                                t.add(NumericType::Int, params[0], t.int(1))
                            });
                            t.apply(t.tuple_index(count, 1), [incr])
                        });
                        let flip = t.mut_lambda([], |t, _| {
                            let not = t.lambda([FlatType::BOOL], |t, params| t.not(params[0]));
                            t.apply(t.tuple_index(on, 1), [not])
                        });
                        t.call("both", [bump, flip])
                    });
                    t.element_on_click("button", [], both, Some(t.escape(t.int_to_string(n))))
                })
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                mut fn both@f0(
                  first@v0: MutFn[Tuple[]],
                  second@v1: MutFn[Tuple[]],
                ) -> Tuple[] {
                  let v2: Tuple[] = v0()
                  let v3: Tuple[] = v1()
                  v3
                }
                lambda l0[](
                  v10: Int,
                ) -> Int {
                  let v11: Int = 1
                  let v12: Int = int_add(v10, v11)
                  v12
                }
                mut lambda l1[
                  v16: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ]() -> Tuple[] {
                  let v13: Fn[Int, Int] = l0[]
                  let v14: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v16, 1)
                  let v15: Tuple[] = v14(v13)
                  v15
                }
                lambda l2[](
                  v18: Bool,
                ) -> Bool {
                  let v19: Bool = bool_not(v18)
                  v19
                }
                mut lambda l3[
                  v23: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]],
                ]() -> Tuple[] {
                  let v20: Fn[Bool, Bool] = l2[]
                  let v21: MutFn[Fn[Bool, Bool], Tuple[]] = tuple_index(v23, 1)
                  let v22: Tuple[] = v21(v20)
                  v22
                }
                mut lambda l4[
                  v26: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                  v27: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]],
                ](
                  v9: ClickEvent,
                ) -> Tuple[] {
                  let v17: MutFn[Tuple[]] = l1[v26]
                  let v24: MutFn[Tuple[]] = l3[v27]
                  let v25: Tuple[] = f0(v17, v24)
                  v25
                }
                state entrypoint Test@e0() -> Html {
                  let v5: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v4: Int = 0
                    v4
                  }
                  let v7: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = cell {
                    let v6: Bool = false
                    v6
                  }
                  let v8: Int = tuple_index(v5, 0)
                  let v28: MutFn[ClickEvent, Tuple[]] = l4[v5, v7]
                  let v29: String = int_to_string(v8)
                  let v30: Html = escape(v29)
                  let v31: Html = element("button", {}, v30) on_click v28
                  v31
                }

                -- after --
                lambda l0[](
                  v10: Int,
                ) -> Int {
                  let v11: Int = 1
                  let v12: Int = int_add(v10, v11)
                  v12
                }
                mut lambda l1[
                  v16: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ]() -> Tuple[] {
                  let v13: Fn[Int, Int] = l0[]
                  let v14: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v16, 1)
                  let v15: Tuple[] = v14(v13)
                  v15
                }
                lambda l2[](
                  v18: Bool,
                ) -> Bool {
                  let v19: Bool = bool_not(v18)
                  v19
                }
                mut lambda l3[
                  v23: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]],
                ]() -> Tuple[] {
                  let v20: Fn[Bool, Bool] = l2[]
                  let v21: MutFn[Fn[Bool, Bool], Tuple[]] = tuple_index(v23, 1)
                  let v22: Tuple[] = v21(v20)
                  v22
                }
                mut lambda l4[
                  v26: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                  v27: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]],
                ](
                  v9: ClickEvent,
                ) -> Tuple[] {
                  let v17: MutFn[Tuple[]] = l1[v26]
                  let v24: MutFn[Tuple[]] = l3[v27]
                  let v32: Tuple[] = v17()
                  let v33: Tuple[] = v24()
                  v33
                }
                state entrypoint Test@e0() -> Html {
                  let v5: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v4: Int = 0
                    v4
                  }
                  let v7: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = cell {
                    let v6: Bool = false
                    v6
                  }
                  let v8: Int = tuple_index(v5, 0)
                  let v28: MutFn[ClickEvent, Tuple[]] = l4[v5, v7]
                  let v29: String = int_to_string(v8)
                  let v30: Html = escape(v29)
                  let v31: Html = element("button", {}, v30) on_click v28
                  v31
                }
            "#]],
        );
    }

    #[test]
    fn should_leave_a_self_recursive_function_alone() {
        check(
            FlatProgramBuilder::new()
                .function("count", [("n", Ty::Int)], Ty::Html, |t| {
                    t.match_(t.lt(ComparableType::Int, t.param("n"), t.int(1)), |m| {
                        m.arm(Pat::True, |t, _| t.text("."));
                        m.arm(Pat::False, |t, _| {
                            t.call("count", [t.sub(NumericType::Int, t.param("n"), t.int(1))])
                        });
                    })
                })
                .entrypoint("Test", [], |t| t.call("count", [t.int(3)]))
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn count@f0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 1
                  let v2: Bool = int_lt(v0, v1)
                  let v7: Html = match v2 {
                    true => {
                      let v3: Html = text(".")
                      v3
                    }
                    false => {
                      let v4: Int = 1
                      let v5: Int = int_sub(v0, v4)
                      let v6: Html = f0(v5)
                      v6
                    }
                  }
                  v7
                }
                entrypoint Test@e0() -> Html {
                  let v8: Int = 3
                  let v9: Html = f0(v8)
                  v9
                }

                -- after --
                fn count@f0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 1
                  let v2: Bool = int_lt(v0, v1)
                  let v7: Html = match v2 {
                    true => {
                      let v3: Html = text(".")
                      v3
                    }
                    false => {
                      let v4: Int = 1
                      let v5: Int = int_sub(v0, v4)
                      let v6: Html = f0(v5)
                      v6
                    }
                  }
                  v7
                }
                entrypoint Test@e0() -> Html {
                  let v8: Int = 3
                  let v9: Html = f0(v8)
                  v9
                }
            "#]],
        );
    }

    #[test]
    fn should_leave_a_function_alone_that_a_lambda_it_binds_calls() {
        check(
            FlatProgramBuilder::new()
                .function("count", [("n", Ty::Int)], Ty::Int, |t| {
                    let n = t.param("n");
                    let rest = t.lambda([], |t, _| {
                        t.call("count", [t.sub(NumericType::Int, n, t.int(1))])
                    });
                    t.match_(t.lt(ComparableType::Int, n, t.int(1)), |m| {
                        m.arm(Pat::True, |t, _| t.int(0));
                        m.arm(Pat::False, |t, _| t.apply(rest, []));
                    })
                })
                .entrypoint("Test", [], |t| {
                    t.escape(t.int_to_string(t.call("count", [t.int(3)])))
                })
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn count@f0(
                  n@v0: Int,
                ) -> Int {
                  let v5: Fn[Int] = l0[v0]
                  let v6: Int = 1
                  let v7: Bool = int_lt(v0, v6)
                  let v10: Int = match v7 {
                    true => {
                      let v8: Int = 0
                      v8
                    }
                    false => {
                      let v9: Int = v5()
                      v9
                    }
                  }
                  v10
                }
                lambda l0[
                  v4: Int,
                ]() -> Int {
                  let v1: Int = 1
                  let v2: Int = int_sub(v4, v1)
                  let v3: Int = f0(v2)
                  v3
                }
                entrypoint Test@e0() -> Html {
                  let v11: Int = 3
                  let v12: Int = f0(v11)
                  let v13: String = int_to_string(v12)
                  let v14: Html = escape(v13)
                  v14
                }

                -- after --
                fn count@f0(
                  n@v0: Int,
                ) -> Int {
                  let v5: Fn[Int] = l0[v0]
                  let v6: Int = 1
                  let v7: Bool = int_lt(v0, v6)
                  let v10: Int = match v7 {
                    true => {
                      let v8: Int = 0
                      v8
                    }
                    false => {
                      let v9: Int = v5()
                      v9
                    }
                  }
                  v10
                }
                lambda l0[
                  v4: Int,
                ]() -> Int {
                  let v1: Int = 1
                  let v2: Int = int_sub(v4, v1)
                  let v3: Int = f0(v2)
                  v3
                }
                entrypoint Test@e0() -> Html {
                  let v11: Int = 3
                  let v12: Int = f0(v11)
                  let v13: String = int_to_string(v12)
                  let v14: Html = escape(v13)
                  v14
                }
            "#]],
        );
    }

    #[test]
    fn should_leave_mutually_recursive_functions_alone() {
        check(
            FlatProgramBuilder::new()
                .declare(IrModifier::Pure, "ping", [("n", Ty::Int)], Ty::Html)
                .declare(IrModifier::Pure, "pong", [("n", Ty::Int)], Ty::Html)
                .define("ping", |t, _| {
                    t.match_(t.lt(ComparableType::Int, t.param("n"), t.int(1)), |m| {
                        m.arm(Pat::True, |t, _| t.text("."));
                        m.arm(Pat::False, |t, _| {
                            t.call("pong", [t.sub(NumericType::Int, t.param("n"), t.int(1))])
                        });
                    })
                })
                .define("pong", |t, _| t.call("ping", [t.param("n")]))
                .entrypoint("Test", [], |t| t.call("ping", [t.int(2)]))
                .build()
                .unwrap(),
            |_| true,
            expect![[r#"
                -- before --
                fn ping@f0(
                  n@v0: Int,
                ) -> Html {
                  let v2: Int = 1
                  let v3: Bool = int_lt(v0, v2)
                  let v8: Html = match v3 {
                    true => {
                      let v4: Html = text(".")
                      v4
                    }
                    false => {
                      let v5: Int = 1
                      let v6: Int = int_sub(v0, v5)
                      let v7: Html = f1(v6)
                      v7
                    }
                  }
                  v8
                }
                fn pong@f1(
                  n@v1: Int,
                ) -> Html {
                  let v9: Html = f0(v1)
                  v9
                }
                entrypoint Test@e0() -> Html {
                  let v10: Int = 2
                  let v11: Html = f0(v10)
                  v11
                }

                -- after --
                fn ping@f0(
                  n@v0: Int,
                ) -> Html {
                  let v2: Int = 1
                  let v3: Bool = int_lt(v0, v2)
                  let v8: Html = match v3 {
                    true => {
                      let v4: Html = text(".")
                      v4
                    }
                    false => {
                      let v5: Int = 1
                      let v6: Int = int_sub(v0, v5)
                      let v7: Html = f1(v6)
                      v7
                    }
                  }
                  v8
                }
                fn pong@f1(
                  n@v1: Int,
                ) -> Html {
                  let v9: Html = f0(v1)
                  v9
                }
                entrypoint Test@e0() -> Html {
                  let v10: Int = 2
                  let v11: Html = f0(v10)
                  v11
                }
            "#]],
        );
    }
}
