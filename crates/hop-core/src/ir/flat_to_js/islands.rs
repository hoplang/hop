use std::collections::BTreeSet;
use std::fmt::Write as _;

use crate::display::join;
use crate::ir::flat_program::{FlatBlock, FlatOp, FlatProgram};
use crate::ir::flat_transform::{eliminate_unused_types, reachable_functions_and_lambdas};
use crate::ir::flat_type::FlatType;
use crate::ir::function_id::FunctionId;
use crate::ir::inline_function_calls;
use crate::ir::ir_page::IrPage;

use super::{emit, js_string, should_inline, types};

pub fn island_program(
    program: FlatProgram,
    page: &IrPage,
) -> Option<(FlatProgram, Vec<FunctionId>)> {
    let body = &program.entrypoints[page.body.index()].body;
    let (reached, created) = reachable_functions_and_lambdas(&program, [body]);
    let mut islands = BTreeSet::new();
    let mut collect = |block: &FlatBlock| {
        block.for_each_block(&mut |block| {
            for binding in &block.bindings {
                if let FlatOp::Island(function, _) = &binding.op {
                    islands.insert(*function);
                }
            }
        });
    };
    collect(body);
    for function in &program.functions {
        if reached.contains(&function.function.id) {
            collect(&function.body);
        }
    }
    for lambda in &program.lambdas {
        if created.contains(&lambda.id) {
            collect(&lambda.body);
        }
    }
    if islands.is_empty() {
        return None;
    }
    let (mut reached, created) = reachable_functions_and_lambdas(
        &program,
        program
            .functions
            .iter()
            .filter(|function| islands.contains(&function.function.id))
            .map(|function| &function.body),
    );
    reached.extend(islands.iter().copied());
    let program = eliminate_unused_types(FlatProgram {
        functions: program
            .functions
            .into_iter()
            .filter(|function| reached.contains(&function.function.id))
            .collect(),
        lambdas: program
            .lambdas
            .into_iter()
            .filter(|lambda| created.contains(&lambda.id))
            .collect(),
        entrypoints: Vec::new(),
        ..program
    });
    Some((program, islands.into_iter().collect()))
}

pub fn island_module(program: FlatProgram, islands: &[FunctionId]) -> String {
    let program = inline_function_calls(program, should_inline);
    let mut source = emit(&program);
    source.push_str("export const islands = {\n");
    for id in islands {
        let function = program
            .functions
            .iter()
            .find(|function| function.function.id == *id)
            .expect("an island is a function of the program");
        let types = function
            .parameters
            .iter()
            .map(|parameter| match &parameter.binder.typ {
                FlatType::Data(typ) => types::data_type_to_string(typ),
                FlatType::Html => unreachable!("an island takes data"),
            });
        let args =
            (0..function.parameters.len()).map(|index| format!(", $.constant(args[{index}])"));
        writeln!(
            source,
            "  {}: (s /*: Scope */, args /*: Readonly<[{}]> */) /*: Html */ => f{id}(s{}),",
            js_string(&id.index().to_string()),
            join(types, ", "),
            args.collect::<String>()
        )
        .unwrap();
    }
    source.push_str("};\n");
    source
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::insert_html_markers;
    use crate::session::Session;
    use expect_test::expect;
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    #[test]
    fn a_module_holds_the_islands_its_page_reaches_and_what_they_call() {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(
            &path,
            indoc! {r#"
                fn Label(text: String) -> Html {
                  <b>{text}</b>
                }

                state fn Counter(label: String, step: Int) -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| set_count(|old| old + step)}>
                    <Label text={label}/>{count.to_string()}
                  </button>
                }

                fn Unused() -> Html {
                  <i>unused</i>
                }

                page Test {
                  fn body() -> Html {
                    <main><Counter label="A" step={2}/></main>
                  }
                }
            "#}
            .to_string(),
        );
        assert_eq!(session.diagnostics(), []);
        let (program, pages) = session.compile_flat(None, None);
        let page = pages
            .iter()
            .find(|page| page.name.as_str() == "Test")
            .expect("the source declares a page Test");
        let (client, islands) =
            island_program(insert_html_markers(program), page).expect("the page reaches an island");
        expect![[r#"
            // @flow strict
            import * as $ from "./runtime.js";
            import { ASSERT } from "./probes.js";
            /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
            /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
            /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
            const t0 /*: () => DomElement */ = $.template(["button", [], [["["], ["]"], ""]]);
            const t1 /*: () => DomElement */ = $.template(["b", [], []]);
            function f0(s /*: Scope */, v5 /*: Tracked<string> */, v6 /*: Tracked<number> */) /*: Html */ {
              const v7 /*: number */ = 0;
              const v8 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 8, v7);
              const v9 /*: Tracked<number> */ = $.memo(s, [v8], () => $.read(v8)[0]);
              const v10 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v8)[1];
              const v19 /*: Tracked<Fn<[T_PointerEvent], Readonly<[]>>> */ = $.memo(s, [v6], () => ((v17 /*: number */, v18 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v11 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                const v15 /*: Fn<[number], number> */ = ((v14 /*: number */) => (v12 /*: number */) /*: number */ => {
                  const v13 /*: number */ = ((v12 + v14) | 0);
                  return v13;
                })(v17);
                const v16 /*: Readonly<[]> */ = v18(v15);
                return v16;
              })($.read(v6), v10));
              const v20 /*: Html */ = f1($.createCallScope(s, 20), v5);
              const v21 /*: () => string */ = () => String($.read(v9));
              const v24 /*: () => DomElement */ = $.lazy(() => {
                const v24 /*: DomElement */ = t0();
                const v24n1 = v24.firstChild;
                ASSERT(v24n1 instanceof Comment, "a clone has the shape of its template");
                const v24n2 = $.closeOf(v24n1);
                ASSERT(v24n2 instanceof Comment, "a clone has the shape of its template");
                const v22 = $.textAt(v24, v24n2.nextSibling);
                ASSERT(v22 instanceof Text, "a clone has the shape of its template");
                $.onClick(v24, v19);
                $.insert(v24, v24n1, v24n2, v20);
                $.effect(s, [v9], (last /*: string | void */) => {
                  const next = v21();
                  if (next !== last) v22.data = next;
                  return next;
                });
                return v24;
              });
              return v24;
            }
            function f1(s /*: Scope */, v25 /*: Tracked<string> */) /*: Html */ {
              const v28 /*: () => DomElement */ = $.lazy(() => {
                const v28 /*: DomElement */ = t1();
                $.effect(s, [v25], () => { $.setText(v28, $.read(v25)); });
                return v28;
              });
              return v28;
            }
            export const islands = {
              "0": (s /*: Scope */, args /*: Readonly<[string, number]> */) /*: Html */ => f0(s, $.constant(args[0]), $.constant(args[1])),
            };
        "#]].assert_eq(&island_module(client, &islands));
    }
}
