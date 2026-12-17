use std::collections::HashSet;

use crate::hop::typing::Pattern;
use crate::ir::flat_program::{
    FlatArrayFold, FlatArrayLoop, FlatBinding, FlatBlock, FlatEntrypoint, FlatFor, FlatFunction,
    FlatLambda, FlatMatch, FlatMatchArm, FlatOp, FlatOptionMap, FlatProgram,
};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::function_id::FunctionId;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_block::IrBlock;
use crate::ir::value_id::ValueId;

/// A pass that removes the bindings nothing reads from every body.
///
/// Every op outside of a body that mutates is pure, so a binding there
/// whose name no later binding, nested block or result reads computes
/// nothing anyone sees, and goes away with the blocks nested in it. A body
/// that mutates keeps every binding. A state whose value and setter nothing
/// reads has a value nobody sees, and an element whose Html nothing reads is
/// never shown, so the state of its node is never seen. A click reads its
/// handler, and a handler nothing applies goes away. A loop variable or binding of a
/// pattern that nothing reads any more goes away too, and becomes `_`. A
/// state fn promises nothing about purity, so a call of one, an apply of a
/// render closure and an interval stay, and so does an op whose blocks keep
/// one, even when nothing reads them.
pub fn eliminate_dead_bindings(program: FlatProgram) -> FlatProgram {
    let effects = Effects::of(&program);
    let functions = program
        .functions
        .into_iter()
        .map(|function| FlatFunction {
            body: eliminate_block(
                function.body,
                &mut HashSet::new(),
                matches!(function.modifier, IrModifier::Mut | IrModifier::Test),
                &effects,
            ),
            ..function
        })
        .collect();
    FlatProgram {
        entrypoints: program
            .entrypoints
            .into_iter()
            .map(|entrypoint| FlatEntrypoint {
                body: eliminate_block(entrypoint.body, &mut HashSet::new(), false, &effects),
                ..entrypoint
            })
            .collect(),
        lambdas: program
            .lambdas
            .into_iter()
            .map(|lambda| FlatLambda {
                body: eliminate_block(
                    lambda.body,
                    &mut HashSet::new(),
                    lambda.modifier == IrModifier::Mut,
                    &effects,
                ),
                ..lambda
            })
            .collect(),
        types: program.types,
        functions,
        value_ids: program.value_ids,
    }
}

struct Effects {
    render_functions: HashSet<FunctionId>,
    render_closures: HashSet<ValueId>,
}

impl Effects {
    fn of(program: &FlatProgram) -> Effects {
        let renders = |typ: &FlatDataType| {
            matches!(typ, FlatDataType::Function(signature)
                if (signature.modifier == IrModifier::State || *signature.result == FlatType::Html))
        };
        let mut render_closures = HashSet::new();
        let mut bodies = Vec::new();
        for function in &program.functions {
            for parameter in &function.parameters {
                if let FlatType::Data(typ) = &parameter.binder.typ
                    && renders(typ)
                {
                    render_closures.insert(parameter.binder.var);
                }
            }
            bodies.push(&function.body);
        }
        for lambda in &program.lambdas {
            for binder in lambda.captures.iter().chain(&lambda.parameters) {
                if let FlatType::Data(typ) = &binder.typ
                    && renders(typ)
                {
                    render_closures.insert(binder.var);
                }
            }
            bodies.push(&lambda.body);
        }
        for entrypoint in &program.entrypoints {
            bodies.push(&entrypoint.body);
        }
        for body in bodies {
            body.for_each_block(&mut |block| {
                for binding in &block.bindings {
                    if let FlatType::Data(typ) = &binding.binder.typ
                        && renders(typ)
                    {
                        render_closures.insert(binding.binder.var);
                    }
                    match &binding.op {
                        FlatOp::Match(match_) => {
                            for arm in &match_.arms {
                                arm.pattern.for_each_binding(&mut |binder| {
                                    if renders(&binder.typ) {
                                        render_closures.insert(binder.var);
                                    }
                                });
                            }
                        }
                        FlatOp::HtmlFor(FlatFor {
                            var: Some(binder), ..
                        })
                        | FlatOp::ArrayLoop(FlatArrayLoop { var: binder, .. })
                        | FlatOp::OptionMap(FlatOptionMap { var: binder, .. })
                            if renders(&binder.typ) =>
                        {
                            render_closures.insert(binder.var);
                        }
                        FlatOp::ArrayFold(FlatArrayFold { acc, var, .. }) => {
                            for binder in [acc, var] {
                                if renders(&binder.typ) {
                                    render_closures.insert(binder.var);
                                }
                            }
                        }
                        _ => {}
                    }
                }
            });
        }
        Effects {
            render_functions: program
                .functions
                .iter()
                .filter(|function| {
                    function.modifier == IrModifier::State || function.return_type == FlatType::Html
                })
                .map(|function| function.function.id)
                .collect(),
            render_closures,
        }
    }

    fn has_effect(&self, op: &FlatOp) -> bool {
        let block = |block: &FlatBlock| block.bindings.iter().any(|b| self.has_effect(&b.op));
        match op {
            FlatOp::Interval(..) => true,
            FlatOp::Call(function, _) => self.render_functions.contains(function),
            FlatOp::Apply(closure, _) => self.render_closures.contains(closure),
            FlatOp::Match(match_) => match_.arms.iter().any(|arm| block(&arm.body)),
            FlatOp::HtmlFor(for_) => block(&for_.body),
            FlatOp::ArrayLoop(loop_) => block(&loop_.body),
            FlatOp::ArrayFold(fold) => block(&fold.body),
            FlatOp::OptionMap(map) => block(&map.body),
            FlatOp::Data(_)
            | FlatOp::State(_)
            | FlatOp::AssertEq(..)
            | FlatOp::HtmlText(_)
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_)
            | FlatOp::Lambda(..) => false,
        }
    }
}

fn eliminate_block(
    block: FlatBlock,
    live: &mut HashSet<ValueId>,
    keep: bool,
    effects: &Effects,
) -> FlatBlock {
    live.insert(block.result);
    let mut kept = Vec::with_capacity(block.bindings.len());
    for binding in block.bindings.into_iter().rev() {
        kept.extend(eliminate_binding(binding, live, keep, effects));
    }
    kept.reverse();
    IrBlock {
        bindings: kept,
        result: block.result,
    }
}

fn eliminate_binding(
    binding: FlatBinding,
    live: &mut HashSet<ValueId>,
    keep: bool,
    effects: &Effects,
) -> Option<FlatBinding> {
    let read = keep || live.contains(&binding.binder.var);
    if !read && !effects.has_effect(&binding.op) {
        return None;
    }
    let IrBinding { binder, op } = binding;
    let op = match op {
        FlatOp::Match(match_) => FlatOp::Match(eliminate_match(match_, live, keep, effects)),
        FlatOp::HtmlFor(FlatFor {
            var,
            array,
            key,
            body,
        }) => {
            let body = eliminate_block(body, live, keep, effects);
            let var = var.filter(|binder| live.contains(&binder.var));
            FlatOp::HtmlFor(FlatFor {
                var,
                array,
                key,
                body,
            })
        }
        FlatOp::ArrayLoop(FlatArrayLoop {
            kind,
            var,
            array,
            body,
        }) => {
            let body = eliminate_block(body, live, keep, effects);
            FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body,
            })
        }
        FlatOp::ArrayFold(FlatArrayFold {
            acc,
            var,
            array,
            init,
            body,
        }) => {
            let body = eliminate_block(body, live, keep, effects);
            FlatOp::ArrayFold(FlatArrayFold {
                acc,
                var,
                array,
                init,
                body,
            })
        }
        FlatOp::OptionMap(FlatOptionMap {
            kind,
            var,
            option,
            body,
        }) => {
            let body = eliminate_block(body, live, keep, effects);
            FlatOp::OptionMap(FlatOptionMap {
                kind,
                var,
                option,
                body,
            })
        }
        op => op,
    };
    op.for_each_operand(&mut |operand| {
        live.insert(operand);
    });
    Some(IrBinding { binder, op })
}

fn eliminate_match(
    match_: FlatMatch,
    live: &mut HashSet<ValueId>,
    keep: bool,
    effects: &Effects,
) -> FlatMatch {
    FlatMatch {
        subject: match_.subject,
        arms: match_
            .arms
            .into_iter()
            .map(|arm| {
                let body = eliminate_block(arm.body, live, keep, effects);
                let mut pattern = arm.pattern;
                pattern.for_each_binding_mut(&mut |binding| {
                    if let Pattern::Binding(binder) = binding
                        && !live.contains(&binder.var)
                    {
                        *binding = Pattern::Wildcard;
                    }
                });
                FlatMatchArm { pattern, body }
            })
            .collect(),
    }
}

#[cfg(test)]
mod tests {

    use super::*;
    use crate::hop::typing::{NumericType, Ty};
    use crate::ir::flat_program::FlatProgram;
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_program_generator::{random_entrypoint_args, random_program};
    use crate::ir::flat_type::FlatType;
    use crate::ir::flat_type_declarations_builder::FlatTypeDeclarationsBuilder;
    use crate::ir::flat_typecheck;
    use crate::ir::runtime::EvalError;
    use crate::ir::runtime::flat_evaluator::{Limits, evaluate_entrypoint};
    use expect_test::{Expect, expect};

    #[test]
    fn fuzz_random_programs_evaluate_identically_after_elimination() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            let entrypoint_args = random_entrypoint_args(&program, u)?;

            let before_program = program.clone();
            let before: Vec<Option<String>> = entrypoint_args
                .iter()
                .map(|(entrypoint, args)| {
                    match evaluate_entrypoint(&program, *entrypoint, args.clone(), Limits::FUZZ) {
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

            let program = eliminate_dead_bindings(program);
            flat_typecheck::typecheck(&program).unwrap();

            for ((entrypoint, args), before) in entrypoint_args.iter().zip(&before) {
                // An entrypoint that hit a limit has no output to preserve.
                let Some(before) = before else {
                    continue;
                };
                let after =
                    evaluate_entrypoint(&program, *entrypoint, args.clone(), Limits::FUZZ).unwrap();
                assert_eq!(
                    before, &after,
                    "entrypoint {entrypoint}\n-- before --\n{before_program}\n-- after --\n{program}"
                );
            }
            Ok(())
        });
    }

    fn check(program: FlatProgram, expected: Expect) {
        let before = program.to_string();
        let after = eliminate_dead_bindings(program).to_string();
        expected.assert_eq(&format!("-- before --\n{before}\n-- after --\n{after}"));
    }

    #[test]
    fn should_keep_a_call_of_a_state_fn_and_an_interval_that_nothing_reads() {
        check(
            FlatProgramBuilder::new()
                .function("double", [("n", Ty::Int)], Ty::Int, |t| t.int(2))
                .state_function("ticker", [], Ty::Tuple(Vec::new()), |t| {
                    let period = t.int(1000);
                    let tick = t.mut_lambda([], |t, _| t.tuple([]));
                    t.interval(period, tick)
                })
                .state_entrypoint("Test", [], |t| {
                    t.call("ticker", []);
                    t.call("double", [t.int(1)]);
                    let period = t.int(500);
                    let tick = t.mut_lambda([], |t, _| t.tuple([]));
                    t.interval(period, tick);
                    t.text("x")
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn double@f0(
                  n@v0: Int,
                ) -> Int {
                  let v1: Int = 2
                  v1
                }
                state fn ticker@f1() -> Tuple[] {
                  let v2: Int = 1000
                  let v4: MutFn[Tuple[]] = l0[]
                  let v5: Tuple[] = interval(v2, v4)
                  v5
                }
                mut lambda l0[]() -> Tuple[] {
                  let v3: Tuple[] = ()
                  v3
                }
                mut lambda l1[]() -> Tuple[] {
                  let v10: Tuple[] = ()
                  v10
                }
                state entrypoint Test@e0() -> Html {
                  let v6: Tuple[] = f1()
                  let v7: Int = 1
                  let v8: Int = f0(v7)
                  let v9: Int = 500
                  let v11: MutFn[Tuple[]] = l1[]
                  let v12: Tuple[] = interval(v9, v11)
                  let v13: Html = text("x")
                  v13
                }

                -- after --
                fn double@f0(
                  n@v0: Int,
                ) -> Int {
                  let v1: Int = 2
                  v1
                }
                state fn ticker@f1() -> Tuple[] {
                  let v2: Int = 1000
                  let v4: MutFn[Tuple[]] = l0[]
                  let v5: Tuple[] = interval(v2, v4)
                  v5
                }
                mut lambda l0[]() -> Tuple[] {
                  let v3: Tuple[] = ()
                  v3
                }
                mut lambda l1[]() -> Tuple[] {
                  let v10: Tuple[] = ()
                  v10
                }
                state entrypoint Test@e0() -> Html {
                  let v6: Tuple[] = f1()
                  let v9: Int = 500
                  let v11: MutFn[Tuple[]] = l1[]
                  let v12: Tuple[] = interval(v9, v11)
                  let v13: Html = text("x")
                  v13
                }
            "#]],
        );
    }

    #[test]
    fn should_keep_a_state_that_a_click_updates_and_the_closure_it_updates_it_with() {
        check(
            FlatProgramBuilder::new()
                .state_entrypoint("Test", [], |t| {
                    let n = t.state(t.int(0));
                    let one = t.lambda([FlatType::INT], |t, _| t.int(1));
                    let set = t.event_handler(|t| t.apply(t.tuple_index(n, 1), [one]));
                    t.element_on_click("button", [], set, Some(t.text("x")))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                lambda l0[](
                  v2: Int,
                ) -> Int {
                  let v3: Int = 1
                  v3
                }
                mut lambda l1[
                  v8: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                  v9: Fn[Int, Int],
                ](
                  v5: ClickEvent,
                ) -> Tuple[] {
                  let v6: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v8, 1)
                  let v7: Tuple[] = v6(v9)
                  v7
                }
                state entrypoint Test@e0() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v4: Fn[Int, Int] = l0[]
                  let v10: MutFn[ClickEvent, Tuple[]] = l1[v1, v4]
                  let v11: Html = text("x")
                  let v12: Html = element("button", {}, v11) on_click v10
                  v12
                }

                -- after --
                lambda l0[](
                  v2: Int,
                ) -> Int {
                  let v3: Int = 1
                  v3
                }
                mut lambda l1[
                  v8: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                  v9: Fn[Int, Int],
                ](
                  v5: ClickEvent,
                ) -> Tuple[] {
                  let v6: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v8, 1)
                  let v7: Tuple[] = v6(v9)
                  v7
                }
                state entrypoint Test@e0() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v4: Fn[Int, Int] = l0[]
                  let v10: MutFn[ClickEvent, Tuple[]] = l1[v1, v4]
                  let v11: Html = text("x")
                  let v12: Html = element("button", {}, v11) on_click v10
                  v12
                }
            "#]],
        );
    }

    #[test]
    fn should_drop_a_closure_that_mutates_and_nothing_applies_and_keep_the_state_a_click_updates() {
        check(
            FlatProgramBuilder::new()
                .state_entrypoint("Test", [], |t| {
                    let n = t.state(t.int(0));
                    let unseen = t.state(t.int(0));
                    let _idle = t.mut_lambda([], |t, _| {
                        let one = t.lambda([FlatType::INT], |t, _| t.int(1));
                        t.apply(t.tuple_index(unseen, 1), [one])
                    });
                    let bump = t.event_handler(|t| {
                        let incr = t.lambda([FlatType::INT], |t, params| {
                            t.add(NumericType::Int, params[0], t.int(1))
                        });
                        t.apply(t.tuple_index(n, 1), [incr])
                    });
                    t.element_on_click("button", [], bump, Some(t.text("x")))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                lambda l0[](
                  v4: Int,
                ) -> Int {
                  let v5: Int = 1
                  v5
                }
                mut lambda l1[
                  v9: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ]() -> Tuple[] {
                  let v6: Fn[Int, Int] = l0[]
                  let v7: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v9, 1)
                  let v8: Tuple[] = v7(v6)
                  v8
                }
                lambda l2[](
                  v12: Int,
                ) -> Int {
                  let v13: Int = 1
                  let v14: Int = int_add(v12, v13)
                  v14
                }
                mut lambda l3[
                  v18: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ](
                  v11: ClickEvent,
                ) -> Tuple[] {
                  let v15: Fn[Int, Int] = l2[]
                  let v16: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v18, 1)
                  let v17: Tuple[] = v16(v15)
                  v17
                }
                state entrypoint Test@e0() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = 0
                  let v3: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v2)
                  let v10: MutFn[Tuple[]] = l1[v3]
                  let v19: MutFn[ClickEvent, Tuple[]] = l3[v1]
                  let v20: Html = text("x")
                  let v21: Html = element("button", {}, v20) on_click v19
                  v21
                }

                -- after --
                lambda l0[](
                  v4: Int,
                ) -> Int {
                  let v5: Int = 1
                  v5
                }
                mut lambda l1[
                  v9: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ]() -> Tuple[] {
                  let v6: Fn[Int, Int] = l0[]
                  let v7: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v9, 1)
                  let v8: Tuple[] = v7(v6)
                  v8
                }
                lambda l2[](
                  v12: Int,
                ) -> Int {
                  let v13: Int = 1
                  let v14: Int = int_add(v12, v13)
                  v14
                }
                mut lambda l3[
                  v18: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ](
                  v11: ClickEvent,
                ) -> Tuple[] {
                  let v15: Fn[Int, Int] = l2[]
                  let v16: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v18, 1)
                  let v17: Tuple[] = v16(v15)
                  v17
                }
                state entrypoint Test@e0() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v19: MutFn[ClickEvent, Tuple[]] = l3[v1]
                  let v20: Html = text("x")
                  let v21: Html = element("button", {}, v20) on_click v19
                  v21
                }
            "#]],
        );
    }

    #[test]
    fn should_drop_a_value_nothing_reads() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let _unused = t.str("value");
                    t.text("Hello")
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "value"
                  let v1: Html = text("Hello")
                  v1
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v1: Html = text("Hello")
                  v1
                }
            "#]],
        );
    }

    #[test]
    fn should_drop_a_dead_match_with_its_arms() {
        check(
            FlatProgramBuilder::new()
                .function("f", [], Ty::Int, |t| t.call("f", []))
                .entrypoint("Test", [("flag", Ty::Bool)], |t| {
                    let _unused = t.match_(t.param("flag"), |m| {
                        m.arm(Pat::True, |t, _| t.call("f", []));
                        m.arm(Pat::False, |t, _| t.int(0));
                    });
                    t.text("Hello")
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn f@f0() -> Int {
                  let v0: Int = f0()
                  v0
                }
                entrypoint Test@e0(
                  flag@v1: Bool,
                ) -> Html {
                  let v4: Int = match v1 {
                    true => {
                      let v2: Int = f0()
                      v2
                    }
                    false => {
                      let v3: Int = 0
                      v3
                    }
                  }
                  let v5: Html = text("Hello")
                  v5
                }

                -- after --
                fn f@f0() -> Int {
                  let v0: Int = f0()
                  v0
                }
                entrypoint Test@e0(
                  flag@v1: Bool,
                ) -> Html {
                  let v5: Html = text("Hello")
                  v5
                }
            "#]],
        );
    }

    #[test]
    fn should_unbind_an_unused_loop_variable() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("items", Ty::array(Ty::String))], |t| {
                    t.html_for(t.param("items"), |t, _| t.text("."))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v3: Html = for v1: String in v0 {
                    let v2: Html = text(".")
                    v2
                  }
                  v3
                }

                -- after --
                entrypoint Test@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v3: Html = for _ in v0 {
                    let v2: Html = text(".")
                    v2
                  }
                  v3
                }
            "#]],
        );
    }

    #[test]
    fn should_unbind_an_unused_option_binding() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::option(Ty::String))], |t| {
                    t.match_(t.param("name"), |m| {
                        m.arm(Pat::some(Pat::bind("n")), |t, _| t.text("some"));
                        m.arm(Pat::None, |t, _| t.text("none"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  name@v0: Option[String],
                ) -> Html {
                  let v4: Html = match v0 {
                    Some(v1: String) => {
                      let v2: Html = text("some")
                      v2
                    }
                    None => {
                      let v3: Html = text("none")
                      v3
                    }
                  }
                  v4
                }

                -- after --
                entrypoint Test@e0(
                  name@v0: Option[String],
                ) -> Html {
                  let v4: Html = match v0 {
                    Some(_) => {
                      let v2: Html = text("some")
                      v2
                    }
                    None => {
                      let v3: Html = text("none")
                      v3
                    }
                  }
                  v4
                }
            "#]],
        );
    }

    #[test]
    fn should_drop_unused_enum_arm_bindings_and_keep_used_ones() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Shape",
                [
                    ("Dot", vec![]),
                    ("Rect", vec![("width", Ty::Int), ("height", Ty::Int)]),
                ],
            )
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .function("width", [("shape", Ty::named("Shape"))], Ty::Int, |t| {
                    t.match_(t.param("shape"), |m| {
                        m.arm(Pat::variant("Dot", []), |t, _| t.int(0));
                        m.arm(
                            Pat::variant(
                                "Rect",
                                [("width", Pat::bind("w")), ("height", Pat::bind("h"))],
                            ),
                            |_, arm| arm.binding("w"),
                        );
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn width@f0(
                  shape@v0: Shape,
                ) -> Int {
                  let v4: Int = match v0 {
                    Shape::Dot => {
                      let v1: Int = 0
                      v1
                    }
                    Shape::Rect {width@v2: Int, height@v3: Int} => {
                      v2
                    }
                  }
                  v4
                }

                -- after --
                fn width@f0(
                  shape@v0: Shape,
                ) -> Int {
                  let v4: Int = match v0 {
                    Shape::Dot => {
                      let v1: Int = 0
                      v1
                    }
                    Shape::Rect {width@v2: Int, height: _} => {
                      v2
                    }
                  }
                  v4
                }
            "#]],
        );
    }
}
