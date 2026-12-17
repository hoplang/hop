use std::collections::BTreeSet;

use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_type::{FlatDataType, FlatType};
use crate::ir::flat_type_declarations::FlatTypeDeclarations;

pub fn eliminate_unused_types(program: FlatProgram) -> FlatProgram {
    let mut pending: Vec<FlatType> = Vec::new();
    let mut bodies = Vec::new();
    for entrypoint in &program.entrypoints {
        pending.extend(
            entrypoint
                .parameters
                .iter()
                .map(|parameter| FlatType::Data(parameter.binder.typ.clone())),
        );
        bodies.push(&entrypoint.body);
    }
    for function in &program.functions {
        pending.extend(
            function
                .parameters
                .iter()
                .map(|parameter| parameter.binder.typ.clone()),
        );
        pending.push(function.return_type.clone());
        bodies.push(&function.body);
    }
    for lambda in &program.lambdas {
        pending.extend(
            lambda
                .captures
                .iter()
                .chain(&lambda.parameters)
                .map(|binder| binder.typ.clone()),
        );
        pending.push(lambda.return_type.clone());
        bodies.push(&lambda.body);
    }
    for body in bodies {
        body.for_each_block(&mut |block| {
            pending.extend(
                block
                    .bindings
                    .iter()
                    .map(|binding| binding.binder.typ.clone()),
            );
        });
    }

    let mut used = BTreeSet::new();
    while let Some(typ) = pending.pop() {
        let FlatType::Data(data) = typ else {
            continue;
        };
        match data {
            FlatDataType::String | FlatDataType::Bool | FlatDataType::Int | FlatDataType::Float => {
            }
            FlatDataType::Array(element) | FlatDataType::Option(element) => {
                pending.push(FlatType::Data(*element));
            }
            FlatDataType::Tuple(elements) => {
                pending.extend(elements.into_iter().map(FlatType::Data));
            }
            FlatDataType::Function(signature) => {
                pending.extend(signature.parameters);
                pending.push(*signature.result);
            }
            FlatDataType::Record(name) => {
                if let Some(record) = program.types.record(&name)
                    && used.insert(name)
                {
                    pending.extend(
                        record
                            .fields
                            .iter()
                            .map(|field| FlatType::Data(field.typ.clone())),
                    );
                }
            }
            FlatDataType::Enum(name) => {
                if let Some(enumeration) = program.types.enumeration(&name)
                    && used.insert(name)
                {
                    pending.extend(
                        enumeration
                            .variants
                            .iter()
                            .flat_map(|variant| &variant.fields)
                            .map(|field| FlatType::Data(field.typ.clone())),
                    );
                }
            }
        }
    }

    FlatProgram {
        types: FlatTypeDeclarations {
            records: program
                .types
                .records
                .into_iter()
                .filter(|record| used.contains(&record.name))
                .collect(),
            enums: program
                .types
                .enums
                .into_iter()
                .filter(|enumeration| used.contains(&enumeration.name))
                .collect(),
        },
        ..program
    }
}

#[cfg(test)]
mod tests {
    use expect_test::{Expect, expect};

    use super::*;
    use crate::hop::typing::Ty;
    use crate::ir::flat_program_builder::FlatProgramBuilder;
    use crate::ir::flat_program_generator::{random_entrypoint_args, random_program};
    use crate::ir::flat_type_declarations_builder::FlatTypeDeclarationsBuilder;
    use crate::ir::flat_typecheck;
    use crate::ir::runtime::EvalError;
    use crate::ir::runtime::flat_evaluator::{Limits, evaluate_entrypoint};

    #[test]
    fn fuzz_random_programs_evaluate_identically_after_elimination() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            let entrypoint_args = random_entrypoint_args(&program, u)?;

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

            let program = eliminate_unused_types(program);
            flat_typecheck::typecheck(&program).unwrap();

            for ((entrypoint, args), before) in entrypoint_args.iter().zip(&before) {
                let Some(before) = before else {
                    continue;
                };
                let after =
                    evaluate_entrypoint(&program, *entrypoint, args.clone(), Limits::FUZZ).unwrap();
                assert_eq!(before, &after, "entrypoint {entrypoint}\n{program}");
            }
            Ok(())
        });
    }

    fn check(program: FlatProgram, expected: Expect) {
        let program = eliminate_unused_types(program);
        let records = program
            .types
            .records
            .iter()
            .map(|record| format!("record {}\n", record.name));
        let enums = program
            .types
            .enums
            .iter()
            .map(|enumeration| format!("enum {}\n", enumeration.name));
        expected.assert_eq(&records.chain(enums).collect::<String>());
    }

    #[test]
    fn should_keep_the_types_a_used_type_reaches_and_drop_the_rest() {
        let types = FlatTypeDeclarationsBuilder::new()
            .record(
                "Item",
                [
                    ("size", Ty::named("Size")),
                    ("tag", Ty::option(Ty::named("Tag"))),
                ],
            )
            .enum_(
                "Size",
                [
                    ("Small", vec![]),
                    ("Large", vec![("by", Ty::named("Step"))]),
                ],
            )
            .record("Step", [("n", Ty::Int)])
            .record("Tag", [("label", Ty::String)])
            .record("Column", [("width", Ty::Int)])
            .enum_("Mode", [("A", vec![]), ("B", vec![])])
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .function(
                    "first",
                    [("items", Ty::array(Ty::named("Item")))],
                    Ty::Int,
                    |t| t.int(0),
                )
                .entrypoint("Test", [], |t| t.text("shown"))
                .build()
                .unwrap(),
            expect![[r#"
                record Item
                record Step
                record Tag
                enum Size
            "#]],
        );
    }

    #[test]
    fn should_keep_a_type_that_only_a_binding_in_a_body_has() {
        let types = FlatTypeDeclarationsBuilder::new()
            .record("Item", [("n", Ty::Int)])
            .record("Column", [("width", Ty::Int)])
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .entrypoint("Test", [], |t| {
                    t.record(t.ty(Ty::named("Item")), [("n", t.int(1))]);
                    t.text("shown")
                })
                .build()
                .unwrap(),
            expect![[r#"
                record Item
            "#]],
        );
    }
}
