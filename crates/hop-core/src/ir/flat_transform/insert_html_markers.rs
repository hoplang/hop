use std::collections::{HashMap, HashSet};

use crate::ir::flat_html_element::FlatHtmlElement;
use crate::ir::flat_program::{
    FlatArrayLoop, FlatBinding, FlatBlock, FlatEntrypoint, FlatFor, FlatFunction, FlatLambda,
    FlatMatch, FlatMatchArm, FlatOp, FlatOptionMap, FlatProgram,
};
use crate::ir::flat_type::FlatType;
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::value_id::{ValueId, ValueIdCounter};

pub fn insert_html_markers(program: FlatProgram) -> FlatProgram {
    let FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        value_ids,
        function_ids,
    } = program;
    let mut inserter = Inserter {
        value_ids,
        slots: HashSet::new(),
        edges: HashMap::new(),
        bound: Vec::new(),
    };
    for function in &functions {
        for parameter in &function.parameters {
            if parameter.binder.typ == FlatType::HTML {
                inserter.slots.insert(parameter.binder.var);
            }
        }
    }
    for lambda in &lambdas {
        for binder in lambda.captures.iter().chain(&lambda.parameters) {
            if binder.typ == FlatType::HTML {
                inserter.slots.insert(binder.var);
            }
        }
    }
    let functions = functions
        .into_iter()
        .map(|function| FlatFunction {
            body: inserter.block(function.body, BlockRole::Kept),
            ..function
        })
        .collect();
    let lambdas = lambdas
        .into_iter()
        .map(|lambda| {
            let role = match lambda.return_type == FlatType::HTML {
                true => BlockRole::Slot,
                false => BlockRole::Kept,
            };
            FlatLambda {
                body: inserter.block(lambda.body, role),
                ..lambda
            }
        })
        .collect();
    let entrypoints = entrypoints
        .into_iter()
        .map(|entrypoint| FlatEntrypoint {
            body: inserter.block(entrypoint.body, BlockRole::Kept),
            ..entrypoint
        })
        .collect();
    FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        value_ids: inserter.value_ids,
        function_ids,
    }
}

#[derive(Clone, Copy)]
struct Edges {
    starts_with_text: bool,
    ends_with_text: bool,
    empty: bool,
}

const TEXT: Edges = Edges {
    starts_with_text: true,
    ends_with_text: true,
    empty: false,
};

const OPAQUE: Edges = Edges {
    starts_with_text: false,
    ends_with_text: false,
    empty: false,
};

#[derive(Clone, Copy)]
enum BlockRole {
    Kept,
    Slot,
    Iteration,
}

struct Inserter {
    value_ids: ValueIdCounter,
    slots: HashSet<ValueId>,
    edges: HashMap<ValueId, Edges>,
    bound: Vec<HashSet<ValueId>>,
}

impl Inserter {
    fn block(&mut self, block: FlatBlock, role: BlockRole) -> FlatBlock {
        self.bound.push(HashSet::new());
        let mut bindings = Vec::new();
        for binding in block.bindings {
            self.binding(binding, &mut bindings);
        }
        let mut block = FlatBlock {
            bindings,
            result: block.result,
        };
        if let BlockRole::Slot | BlockRole::Iteration = role
            && self.is_slot(block.result)
        {
            block.result = self.bind(FlatOp::HtmlSlot(block.result), OPAQUE, &mut block.bindings);
        }
        if let BlockRole::Iteration = role {
            let edges = self.edges(block.result);
            if edges.starts_with_text && edges.ends_with_text {
                let separator = self.bind(FlatOp::HtmlSeparator, OPAQUE, &mut block.bindings);
                let parts = vec![block.result, separator];
                let edges = self.concat_edges(&parts);
                block.result = self.bind(FlatOp::HtmlConcat(parts), edges, &mut block.bindings);
            }
        }
        self.bound.pop();
        block
    }

    fn is_slot(&self, html: ValueId) -> bool {
        self.slots.contains(&html) || !self.bound.last().is_some_and(|bound| bound.contains(&html))
    }

    fn binding(&mut self, binding: FlatBinding, out: &mut Vec<FlatBinding>) {
        let IrBinding { binder, op } = binding;
        let html = binder.typ == FlatType::HTML;
        let op = match op {
            FlatOp::Match(FlatMatch { subject, arms }) => FlatOp::Match(FlatMatch {
                subject,
                arms: arms
                    .into_iter()
                    .map(|arm| {
                        let role = match html {
                            true => BlockRole::Slot,
                            false => BlockRole::Kept,
                        };
                        FlatMatchArm {
                            body: self.block(arm.body, role),
                            ..arm
                        }
                    })
                    .collect(),
            }),
            FlatOp::ArrayLoop(array_loop) => FlatOp::ArrayLoop(FlatArrayLoop {
                body: self.block(array_loop.body, BlockRole::Kept),
                ..array_loop
            }),
            FlatOp::OptionMap(map) => FlatOp::OptionMap(FlatOptionMap {
                body: self.block(map.body, BlockRole::Kept),
                ..map
            }),
            FlatOp::HtmlFor(for_) => FlatOp::HtmlFor(FlatFor {
                body: self.block(for_.body, BlockRole::Iteration),
                ..for_
            }),
            FlatOp::HtmlConcat(parts) => FlatOp::HtmlConcat(self.mark_parts(parts, out)),
            FlatOp::HtmlElement(element) => {
                let children = element.children.map(|child| match self.is_slot(child) {
                    true => self.bind(FlatOp::HtmlSlot(child), OPAQUE, out),
                    false => child,
                });
                FlatOp::HtmlElement(FlatHtmlElement {
                    children,
                    ..element
                })
            }
            op => op,
        };
        match &op {
            FlatOp::HtmlText(_) | FlatOp::HtmlEscape(_) => {
                self.edges.insert(binder.var, TEXT);
            }
            FlatOp::HtmlSlot(_)
            | FlatOp::HtmlSeparator
            | FlatOp::HtmlElement(_)
            | FlatOp::Island(..) => {
                self.edges.insert(binder.var, OPAQUE);
            }
            FlatOp::HtmlConcat(parts) => {
                let edges = self.concat_edges(parts);
                self.edges.insert(binder.var, edges);
            }
            FlatOp::Call(..) | FlatOp::Apply(..) | FlatOp::Match(_) | FlatOp::HtmlFor(_)
                if html =>
            {
                self.slots.insert(binder.var);
            }
            _ => {}
        }
        self.bound
            .last_mut()
            .expect("a binding is in a block")
            .insert(binder.var);
        out.push(IrBinding { binder, op });
    }

    fn edges(&self, html: ValueId) -> Edges {
        match self.is_slot(html) {
            true => OPAQUE,
            false => self.edges[&html],
        }
    }

    fn concat_edges(&self, parts: &[ValueId]) -> Edges {
        let shown: Vec<Edges> = parts
            .iter()
            .map(|part| self.edges(*part))
            .filter(|edges| !edges.empty)
            .collect();
        match (shown.first(), shown.last()) {
            (Some(first), Some(last)) => Edges {
                starts_with_text: first.starts_with_text,
                ends_with_text: last.ends_with_text,
                empty: false,
            },
            _ => Edges {
                starts_with_text: false,
                ends_with_text: false,
                empty: true,
            },
        }
    }

    fn bind(&mut self, op: FlatOp, edges: Edges, out: &mut Vec<FlatBinding>) -> ValueId {
        let var = self.value_ids.next();
        out.push(IrBinding {
            binder: IrBinder {
                var,
                typ: FlatType::HTML,
            },
            op,
        });
        self.edges.insert(var, edges);
        self.bound
            .last_mut()
            .expect("a binding is in a block")
            .insert(var);
        var
    }

    fn mark_parts(&mut self, parts: Vec<ValueId>, out: &mut Vec<FlatBinding>) -> Vec<ValueId> {
        let mut marked = Vec::new();
        let mut after_text = false;
        for part in parts {
            if self.is_slot(part) {
                marked.push(self.bind(FlatOp::HtmlSlot(part), OPAQUE, out));
                after_text = false;
                continue;
            }
            let edges = self.edges(part);
            if !edges.empty {
                if after_text && edges.starts_with_text {
                    marked.push(self.bind(FlatOp::HtmlSeparator, OPAQUE, out));
                }
                after_text = edges.ends_with_text;
            }
            marked.push(part);
        }
        marked
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::runtime::flat_evaluator::{Limits, evaluate_page};
    use crate::session::Session;
    use crate::symbols::type_name::TypeName;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    fn check(source: &str, expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let (program, pages) = session.compile_flat(None, None);
        let program = insert_html_markers(program);
        let page = TypeName::parse("Test").unwrap();
        let html = evaluate_page(&program, &pages, &page, HashMap::new(), None, Limits::FUZZ)
            .expect("the page renders");
        expected.assert_eq(&format!("-- flat --\n{program}\n-- html --\n{html}\n"));
    }

    #[test]
    fn marks_a_call_among_texts_and_separates_adjacent_texts() {
        check(
            indoc! {r#"
                fn Item(label: String) -> Html {
                  <b>{label}</b>
                }

                page Test {
                  fn body() -> Html {
                    let label = "B";
                    <p>A{label}<Item label={label}/>C</p>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Item@f0(
                  label@v7: String,
                ) -> Html {
                  let v8: Html = escape(v7)
                  let v9: Html = concat(v8)
                  let v10: Html = element("b", {}, v9)
                  v10
                }
                entrypoint body@e0() -> Html {
                  let v0: String = "B"
                  let v1: Html = text("A")
                  let v2: Html = escape(v0)
                  let v3: Html = f0(v0)
                  let v4: Html = text("C")
                  let v11: Html = separator()
                  let v12: Html = slot(v3)
                  let v5: Html = concat(v1, v11, v2, v12, v4)
                  let v6: Html = element("p", {}, v5)
                  v6
                }

                -- html --
                <p>A<!---->B<!--[--><b>B</b><!--]-->C</p>
            "#]],
        );
    }

    #[test]
    fn marks_matches_loops_and_html_parameters() {
        check(
            indoc! {r#"
                fn Wrap(children: Html) -> Html {
                  <div>{children}</div>
                }

                page Test {
                  fn body() -> Html {
                    let names = ["A", "B"];
                    let flag = true;
                    <Wrap>
                      {match flag {
                        true => <i>yes</i>,
                        false => <></>,
                      }}
                      {for name in names { <>{name}</> }}
                    </Wrap>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Wrap@f0(
                  children@v15: Html,
                ) -> Html {
                  let v18: Html = slot(v15)
                  let v16: Html = concat(v18)
                  let v17: Html = element("div", {}, v16)
                  v17
                }
                entrypoint body@e0() -> Html {
                  let v0: String = "A"
                  let v1: String = "B"
                  let v2: Array[String] = [v0, v1]
                  let v3: Bool = true
                  let v8: Html = match v3 {
                    true => {
                      let v4: Html = text("yes")
                      let v5: Html = concat(v4)
                      let v6: Html = element("i", {}, v5)
                      v6
                    }
                    false => {
                      let v7: Html = concat()
                      v7
                    }
                  }
                  let v12: Html = for v9: String in v2 {
                    let v10: Html = escape(v9)
                    let v11: Html = concat(v10)
                    let v19: Html = separator()
                    let v20: Html = concat(v11, v19)
                    v20
                  }
                  let v21: Html = slot(v8)
                  let v22: Html = slot(v12)
                  let v13: Html = concat(v21, v22)
                  let v14: Html = f0(v13)
                  v14
                }

                -- html --
                <div><!--[--><!--[--><i>yes</i><!--]--><!--[-->A<!---->B<!----><!--]--><!--]--></div>
            "#]],
        );
    }

    #[test]
    fn separates_texts_that_meet_across_fragments() {
        check(
            indoc! {r#"
                page Test {
                  fn body() -> Html {
                    let a = "A";
                    let b = "B";
                    <p>{a}<></>{<>{b}</>}</p>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0() -> Html {
                  let v0: String = "A"
                  let v1: String = "B"
                  let v2: Html = escape(v0)
                  let v3: Html = concat()
                  let v4: Html = escape(v1)
                  let v5: Html = concat(v4)
                  let v8: Html = separator()
                  let v6: Html = concat(v2, v3, v8, v5)
                  let v7: Html = element("p", {}, v6)
                  v7
                }

                -- html --
                <p>A<!---->B</p>
            "#]],
        );
    }
}
