use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_transform;

pub fn optimize_flat(program: FlatProgram) -> FlatProgram {
    let program = flat_transform::inline_function_calls(program, |_| true);
    let program = flat_transform::perform_partial_evaluation(program);
    let program = flat_transform::eliminate_dead_bindings(program);
    let program = flat_transform::eliminate_unreachable_functions(program);
    let program = flat_transform::eliminate_unused_types(program);
    program
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hop::typing::{NumericType, Ty};
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_type::FlatType;
    use expect_test::{Expect, expect};

    fn check(program: FlatProgram, expected: Expect) {
        let before = program.to_string();
        let after = optimize_flat(program).to_string();
        expected.assert_eq(&format!("-- before --\n{before}\n-- after --\n{after}"));
    }

    #[test]
    fn should_render_the_body_of_a_closure_a_called_function_applies_in_place() {
        check(
            FlatProgramBuilder::new()
                .function(
                    "Rows",
                    [
                        ("items", Ty::array(Ty::String)),
                        ("row", Ty::function([Ty::String], Ty::Html)),
                    ],
                    Ty::Html,
                    |t| {
                        let rows =
                            t.html_for(t.param("items"), |t, item| t.apply(t.param("row"), [item]));
                        t.element("ul", [], Some(rows))
                    },
                )
                .entrypoint("Test", [("items", Ty::array(Ty::String))], |t| {
                    let row = t.lambda([FlatType::STRING], |t, params| {
                        t.element("li", [], Some(t.escape(params[0])))
                    });
                    t.call("Rows", [t.param("items"), row])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn Rows@f0(
                  items@v0: Array[String],
                  row@v1: Fn[String, Html],
                ) -> Html {
                  let v4: Html = for v2: String in v0 {
                    let v3: Html = v1(v2)
                    v3
                  }
                  let v5: Html = element("ul", {}, v4)
                  v5
                }
                lambda l0[](
                  v7: String,
                ) -> Html {
                  let v8: Html = escape(v7)
                  let v9: Html = element("li", {}, v8)
                  v9
                }
                entrypoint Test@e0(
                  items@v6: Array[String],
                ) -> Html {
                  let v10: Fn[String, Html] = l0[]
                  let v11: Html = f0(v6, v10)
                  v11
                }

                -- after --
                entrypoint Test@e0(
                  items@v6: Array[String],
                ) -> Html {
                  let v14: Html = for v12: String in v6 {
                    let v16: Html = escape(v12)
                    let v17: Html = element("li", {}, v16)
                    v17
                  }
                  let v15: Html = element("ul", {}, v14)
                  v15
                }
            "#]],
        );
    }

    #[test]
    fn should_leave_only_the_computations_an_entrypoint_renders() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Items", [("items", Ty::array(Ty::String))], |t| {
                    let _unused = t.str("value");
                    t.element(
                        "ul",
                        [],
                        Some(t.html_for(t.param("items"), |t, item| {
                            t.element("li", vec![], Some(t.escape(item)))
                        })),
                    )
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Items@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v1: String = "value"
                  let v5: Html = for v2: String in v0 {
                    let v3: Html = escape(v2)
                    let v4: Html = element("li", {}, v3)
                    v4
                  }
                  let v6: Html = element("ul", {}, v5)
                  v6
                }

                -- after --
                entrypoint Items@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v5: Html = for v2: String in v0 {
                    let v3: Html = escape(v2)
                    let v4: Html = element("li", {}, v3)
                    v4
                  }
                  let v6: Html = element("ul", {}, v5)
                  v6
                }
            "#]],
        );
    }

    #[test]
    fn should_select_an_arm_and_drop_what_the_match_read() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let flag = t.bool(true);
                    t.html_concat([t.match_(flag, |m| {
                        m.arm(Pat::True, |t, _| t.html_concat(vec![t.text("yes")]));
                        m.arm(Pat::False, |t, _| t.html_concat(vec![]));
                    })])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Bool = true
                  let v4: Html = match v0 {
                    true => {
                      let v1: Html = text("yes")
                      let v2: Html = concat(v1)
                      v2
                    }
                    false => {
                      let v3: Html = concat()
                      v3
                    }
                  }
                  let v5: Html = concat(v4)
                  v5
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v1: Html = text("yes")
                  v1
                }
            "#]],
        );
    }

    #[test]
    fn should_inline_a_call_and_fold_what_its_argument_makes_constant() {
        check(
            FlatProgramBuilder::new()
                .function("double", [("x", Ty::Int)], Ty::Int, |t| {
                    t.add(NumericType::Int, t.param("x"), t.param("x"))
                })
                .entrypoint("Test", [], |t| {
                    t.escape(t.int_to_string(t.call("double", [t.int(21)])))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn double@f0(
                  x@v0: Int,
                ) -> Int {
                  let v1: Int = int_add(v0, v0)
                  v1
                }
                entrypoint Test@e0() -> Html {
                  let v2: Int = 21
                  let v3: Int = f0(v2)
                  let v4: String = int_to_string(v3)
                  let v5: Html = escape(v4)
                  v5
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v5: Html = text("42")
                  v5
                }
            "#]],
        );
    }
}
