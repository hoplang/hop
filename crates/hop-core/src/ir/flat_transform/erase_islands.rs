use crate::ir::flat_program::{FlatBlock, FlatOp, FlatProgram};

pub fn erase_islands(mut program: FlatProgram) -> FlatProgram {
    fn erase(block: &mut FlatBlock) {
        for binding in &mut block.bindings {
            match &mut binding.op {
                FlatOp::Island(function, args) => {
                    binding.op = FlatOp::Call(*function, std::mem::take(args));
                }
                FlatOp::Match(match_) => {
                    for arm in &mut match_.arms {
                        erase(&mut arm.body);
                    }
                }
                FlatOp::HtmlFor(for_) => erase(&mut for_.body),
                FlatOp::ArrayLoop(loop_) => erase(&mut loop_.body),
                FlatOp::ArrayFold(fold) => erase(&mut fold.body),
                FlatOp::OptionMap(map) => erase(&mut map.body),
                FlatOp::Data(_)
                | FlatOp::Call(..)
                | FlatOp::Lambda(..)
                | FlatOp::Apply(..)
                | FlatOp::State(_)
                | FlatOp::AssertEq(..)
                | FlatOp::Interval(..)
                | FlatOp::KeydownListener(_)
                | FlatOp::HtmlText(_)
                | FlatOp::HtmlSlot(_)
                | FlatOp::HtmlSeparator
                | FlatOp::HtmlEscape(_)
                | FlatOp::HtmlConcat(_)
                | FlatOp::HtmlElement(_) => {}
            }
        }
    }
    for function in &mut program.functions {
        erase(&mut function.body);
    }
    for lambda in &mut program.lambdas {
        erase(&mut lambda.body);
    }
    for entrypoint in &mut program.entrypoints {
        erase(&mut entrypoint.body);
    }
    program
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hop::typing::Ty;
    use crate::ir::flat_program_builder::FlatProgramBuilder;
    use crate::ir::flat_type::IrModifier;
    use expect_test::expect;

    #[test]
    fn turns_every_island_into_a_call() {
        let program = FlatProgramBuilder::new()
            .declare(IrModifier::State, "Card", [("label", Ty::String)], Ty::Html)
            .define("Card", |t, _| t.escape(t.param("label")))
            .entrypoint("Test", [("items", Ty::array(Ty::Int))], |t| {
                let first = t.island("Card", [t.str("A")]);
                let rest = t.html_for_unbound(t.param("items"), |t| t.island("Card", [t.str("B")]));
                t.html_concat([first, rest])
            })
            .build()
            .unwrap();
        expect![[r#"
            state fn Card@f0(
              label@v0: String,
            ) -> Html {
              let v1: Html = escape(v0)
              v1
            }
            entrypoint Test@e0(
              items@v2: Array[Int],
            ) -> Html {
              let v3: String = "A"
              let v4: Html = f0(v3)
              let v7: Html = for _ in v2 {
                let v5: String = "B"
                let v6: Html = f0(v5)
                v6
              }
              let v8: Html = concat(v4, v7)
              v8
            }
        "#]]
        .assert_eq(&erase_islands(program).to_string());
    }
}
