use crate::definition_link::DefinitionLink;
use crate::document::DocumentRange;
use crate::hop::parsing::ParsedPattern;
use crate::hop::typing::context::Context;
use crate::hop::typing::r#type::{DataType, Type};
use crate::hop::typing::type_env::{Name, NameKind, TypeEnv};
use crate::hop::typing::type_error::{TypeError, TypeErrorKind};
use crate::hop::typing::type_registry::{ResolvedType, TypeRegistry};
use crate::hop::typing::typed_pattern::{
    Constructor, Literal, TypedBinder, TypedField, TypedPattern,
};
use crate::symbols::var_name::VarName;

/// Typecheck a pattern against the type of the value it matches. Every
/// variable the pattern binds is appended to `bindings` with its type and the
/// range where it is bound. A pattern binds each name at most once.
pub fn typecheck_pattern(
    parsed: &ParsedPattern,
    subject_type: &DataType,
    type_env: &TypeEnv,
    registry: &TypeRegistry,
    bindings: &mut Vec<(VarName, Type, DocumentRange)>,
    definition_links: &mut Vec<DefinitionLink>,
    errors: &mut Vec<TypeError>,
) -> Option<TypedPattern> {
    if let ParsedPattern::EnumVariant {
        type_name,
        type_name_range,
        ..
    }
    | ParsedPattern::Record {
        type_name,
        type_name_range,
        ..
    } = parsed
    {
        let Some(Name {
            kind: NameKind::Type(pattern_type),
            definition_range,
            ..
        }) = type_env.names.get(type_name.as_str())
        else {
            errors.push(TypeError::new(
                TypeErrorKind::UndefinedType {
                    type_name: type_name.clone(),
                },
                type_name_range.clone(),
            ));
            return None;
        };
        definition_links.push(DefinitionLink {
            use_range: type_name_range.clone(),
            definition_range: definition_range.clone(),
        });
        if pattern_type != subject_type {
            errors.push(TypeError::new(
                TypeErrorKind::PatternTypeMismatch {
                    expected: Type::Data(subject_type.clone()),
                },
                parsed.range().clone(),
            ));
            return None;
        }
    }
    match (parsed, registry.resolve(subject_type)) {
        (ParsedPattern::Wildcard { .. }, _) => Some(TypedPattern::Wildcard),

        (ParsedPattern::Binding { name, range }, _) => {
            if bindings.iter().any(|(bound, _, _)| bound == name) {
                errors.push(TypeError::new(
                    TypeErrorKind::DuplicatePatternBinding { name: name.clone() },
                    range.clone(),
                ));
                return None;
            }
            bindings.push((
                name.clone(),
                Type::Data(subject_type.clone()),
                range.clone(),
            ));
            Some(TypedPattern::Binding(TypedBinder {
                var: name.clone(),
                typ: Type::Data(subject_type.clone()),
            }))
        }

        (ParsedPattern::BoolTrue { .. }, Some(ResolvedType::Bool)) => {
            Some(TypedPattern::Constructor {
                constructor: Constructor::BoolTrue,
                args: Vec::new(),
                fields: Vec::new(),
            })
        }

        (ParsedPattern::BoolFalse { .. }, Some(ResolvedType::Bool)) => {
            Some(TypedPattern::Constructor {
                constructor: Constructor::BoolFalse,
                args: Vec::new(),
                fields: Vec::new(),
            })
        }

        (ParsedPattern::IntLiteral { value, .. }, Some(ResolvedType::Int)) => {
            Some(TypedPattern::Constructor {
                constructor: Constructor::Literal(Literal::Int(*value)),
                args: Vec::new(),
                fields: Vec::new(),
            })
        }

        (ParsedPattern::StringLiteral { value, .. }, Some(ResolvedType::String)) => {
            let value = value.cook(&mut |ch, range| {
                errors.push(TypeError::new(
                    TypeErrorKind::InvalidEscapeSequence { ch },
                    range,
                ));
            })?;
            Some(TypedPattern::Constructor {
                constructor: Constructor::Literal(Literal::String(value)),
                args: Vec::new(),
                fields: Vec::new(),
            })
        }

        (ParsedPattern::OptionSome { inner, .. }, Some(ResolvedType::Option(inner_type))) => {
            let typed_inner = typecheck_pattern(
                inner,
                inner_type,
                type_env,
                registry,
                bindings,
                definition_links,
                errors,
            )?;
            Some(TypedPattern::Constructor {
                constructor: Constructor::OptionSome,
                args: vec![typed_inner],
                fields: Vec::new(),
            })
        }

        (ParsedPattern::OptionNone { .. }, Some(ResolvedType::Option(_))) => {
            Some(TypedPattern::Constructor {
                constructor: Constructor::OptionNone,
                args: Vec::new(),
                fields: Vec::new(),
            })
        }

        (
            ParsedPattern::EnumVariant {
                type_name,
                variant_name,
                fields,
                constructor_range,
                ..
            },
            Some(ResolvedType::Enum { variants, .. }),
        ) => {
            let variant_fields = variants
                .iter()
                .find(|variant| variant.name.as_str() == variant_name.as_str())
                .map(|variant| variant.fields.as_slice());

            let Some(variant_fields) = variant_fields else {
                errors.push(TypeError::new(
                    TypeErrorKind::UndefinedEnumVariant {
                        type_name: type_name.clone(),
                        variant_name: variant_name.clone(),
                    },
                    constructor_range.clone(),
                ));
                return None;
            };

            let mut typed_fields: Vec<TypedField> = Vec::new();
            for (field_name, field_name_range, field_pattern) in fields {
                let found = variant_fields
                    .iter()
                    .enumerate()
                    .find(|(_, f)| &f.name == field_name);

                match found {
                    Some(_) if typed_fields.iter().any(|f| &f.name == field_name) => {
                        errors.push(TypeError::new(
                            TypeErrorKind::EnumVariantDuplicateField {
                                type_name: type_name.clone(),
                                variant_name: variant_name.clone(),
                                field_name: field_name.clone(),
                            },
                            field_name_range.clone(),
                        ));
                        return None;
                    }
                    Some((index, field)) => {
                        typed_fields.push(TypedField {
                            name: field_name.clone(),
                            index,
                            pattern: typecheck_pattern(
                                field_pattern,
                                &field.typ,
                                type_env,
                                registry,
                                bindings,
                                definition_links,
                                errors,
                            )?,
                        });
                    }
                    None => {
                        errors.push(TypeError::new(
                            TypeErrorKind::EnumVariantUnknownField {
                                type_name: type_name.clone(),
                                variant_name: variant_name.clone(),
                                field_name: field_name.clone(),
                            },
                            field_name_range.clone(),
                        ));
                        return None;
                    }
                }
            }

            if fields.len() < variant_fields.len() {
                let missing_fields = variant_fields
                    .iter()
                    .filter(|f| !fields.iter().any(|(name, _, _)| name == &f.name))
                    .map(|f| f.name.clone())
                    .collect::<Vec<_>>();
                errors.push(TypeError::new(
                    TypeErrorKind::EnumVariantMissingFields {
                        type_name: type_name.clone(),
                        variant_name: variant_name.clone(),
                        missing_fields,
                    },
                    constructor_range.clone(),
                ));
                return None;
            }

            Some(TypedPattern::Constructor {
                constructor: Constructor::EnumVariant {
                    type_name: type_name.clone(),
                    variant_name: variant_name.clone(),
                },
                args: Vec::new(),
                fields: typed_fields,
            })
        }

        (
            ParsedPattern::Record {
                type_name,
                type_name_range,
                fields,
                ..
            },
            Some(ResolvedType::Record {
                fields: subject_fields,
                ..
            }),
        ) => {
            let mut typed_fields: Vec<TypedField> = Vec::new();
            for (field_name, field_name_range, field_pattern) in fields {
                let found = subject_fields
                    .iter()
                    .enumerate()
                    .find(|(_, f)| &f.name == field_name);

                match found {
                    Some(_) if typed_fields.iter().any(|f| &f.name == field_name) => {
                        errors.push(TypeError::new(
                            TypeErrorKind::RecordDuplicateField {
                                field_name: field_name.clone(),
                                type_name: type_name.clone(),
                            },
                            field_name_range.clone(),
                        ));
                        return None;
                    }
                    Some((index, field)) => {
                        typed_fields.push(TypedField {
                            name: field_name.clone(),
                            index,
                            pattern: typecheck_pattern(
                                field_pattern,
                                &field.typ,
                                type_env,
                                registry,
                                bindings,
                                definition_links,
                                errors,
                            )?,
                        });
                    }
                    None => {
                        errors.push(TypeError::new(
                            TypeErrorKind::RecordUnknownField {
                                field_name: field_name.clone(),
                                type_name: type_name.clone(),
                            },
                            field_name_range.clone(),
                        ));
                        return None;
                    }
                }
            }

            if fields.len() < subject_fields.len() {
                let missing_fields = subject_fields
                    .iter()
                    .filter(|f| !fields.iter().any(|(name, _, _)| name == &f.name))
                    .map(|f| f.name.clone())
                    .collect::<Vec<_>>();
                errors.push(TypeError::new(
                    TypeErrorKind::RecordMissingFields {
                        type_name: type_name.clone(),
                        missing_fields,
                    },
                    type_name_range.clone(),
                ));
                return None;
            }

            Some(TypedPattern::Constructor {
                constructor: Constructor::Record {
                    type_name: type_name.clone(),
                },
                args: Vec::new(),
                fields: typed_fields,
            })
        }

        (ParsedPattern::Tuple { args, .. }, Some(ResolvedType::Tuple(elements)))
            if args.len() == elements.len() =>
        {
            let typed_args = args
                .iter()
                .zip(elements)
                .map(|(arg, element)| {
                    typecheck_pattern(
                        arg,
                        element,
                        type_env,
                        registry,
                        bindings,
                        definition_links,
                        errors,
                    )
                })
                .collect::<Option<Vec<_>>>()?;
            Some(TypedPattern::Constructor {
                constructor: Constructor::Tuple,
                args: typed_args,
                fields: Vec::new(),
            })
        }

        _ => {
            errors.push(TypeError::new(
                TypeErrorKind::PatternTypeMismatch {
                    expected: Type::Data(subject_type.clone()),
                },
                parsed.range().clone(),
            ));
            None
        }
    }
}

pub fn typecheck_irrefutable_pattern(
    pattern: &ParsedPattern,
    typ: &Type,
    refutable: TypeErrorKind,
    bindings: &mut Vec<(VarName, Type, DocumentRange)>,
    cx: &mut Context<'_>,
) -> Option<TypedPattern> {
    Some(match pattern {
        ParsedPattern::Binding { name, range } => {
            bindings.push((name.clone(), typ.clone(), range.clone()));
            TypedPattern::Binding(TypedBinder {
                var: name.clone(),
                typ: typ.clone(),
            })
        }
        ParsedPattern::Wildcard { .. } => TypedPattern::Wildcard,
        pattern => {
            if let Some(refutable_pattern) = refutable_part(pattern) {
                cx.errors
                    .push(TypeError::new(refutable, refutable_pattern.range().clone()));
                return None;
            }
            let Type::Data(data) = typ else {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::PatternTypeMismatch {
                        expected: typ.clone(),
                    },
                    pattern.range().clone(),
                ));
                return None;
            };
            typecheck_pattern(
                pattern,
                data,
                cx.type_env,
                cx.registry,
                bindings,
                cx.definition_links,
                cx.errors,
            )?
        }
    })
}

fn refutable_part(pattern: &ParsedPattern) -> Option<&ParsedPattern> {
    match pattern {
        ParsedPattern::Wildcard { .. } | ParsedPattern::Binding { .. } => None,
        ParsedPattern::Tuple { args, .. } => args.iter().find_map(refutable_part),
        ParsedPattern::Record { fields, .. } => fields
            .iter()
            .find_map(|(_, _, field)| refutable_part(field)),
        ParsedPattern::BoolTrue { .. }
        | ParsedPattern::BoolFalse { .. }
        | ParsedPattern::IntLiteral { .. }
        | ParsedPattern::StringLiteral { .. }
        | ParsedPattern::OptionSome { .. }
        | ParsedPattern::OptionNone { .. }
        | ParsedPattern::EnumVariant { .. } => Some(pattern),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::document::DocumentCursor;
    use crate::document_annotator::DocumentAnnotator;
    use crate::hop::parsing::parse_pattern;
    use crate::hop::typing::test_module_builder::TestModuleBuilder;
    use crate::hop::typing::type_registry_builder::{Ty, TypeRegistryBuilder, test_module};
    use expect_test::{Expect, expect};

    fn check(
        module: impl Into<TestModuleBuilder>,
        subject: Ty,
        pattern_str: &str,
    ) -> (String, bool) {
        let module = module.into().build();
        let type_env = module.type_env();
        let subject_type = DataType::from(subject);
        let mut iter = DocumentCursor::new(test_module(), pattern_str.to_string());
        let mut comments = Vec::new();
        let mut errors = Vec::new();
        let parsed = parse_pattern(&mut iter, &mut comments, &mut errors);
        let Ok(parsed) = parsed else {
            panic!("failed to parse pattern `{pattern_str}`: {errors:?}");
        };
        if !errors.is_empty() {
            panic!("failed to parse pattern `{pattern_str}`: {errors:?}");
        }
        if iter.peek().is_some() {
            panic!("trailing input after pattern `{pattern_str}`");
        }

        let mut bindings = Vec::new();
        let mut type_errors = Vec::new();
        match typecheck_pattern(
            &parsed,
            &subject_type,
            &type_env,
            module.registry(),
            &mut bindings,
            &mut Vec::new(),
            &mut type_errors,
        ) {
            Some(typed) if type_errors.is_empty() => {
                let mut actual = format!("{typed}\n");
                for (name, typ, _) in &bindings {
                    actual.push_str(&format!("{name}: {typ}\n"));
                }
                (actual, true)
            }
            _ => (
                DocumentAnnotator::new()
                    .with_severity_label()
                    .without_location()
                    .without_line_numbers()
                    .annotate(type_errors.iter().map(|e| e.to_diagnostic()))
                    .render(),
                false,
            ),
        }
    }

    fn accept(
        module: impl Into<TestModuleBuilder>,
        subject: Ty,
        pattern_str: &str,
        expected: Expect,
    ) {
        let (actual, ok) = check(module, subject, pattern_str);
        if !ok {
            panic!("expected pattern to typecheck, got error:\n{actual}");
        }
        expected.assert_eq(&actual);
    }

    fn reject(
        module: impl Into<TestModuleBuilder>,
        subject: Ty,
        pattern_str: &str,
        expected: Expect,
    ) {
        let (actual, ok) = check(module, subject, pattern_str);
        if ok {
            panic!("expected a typecheck error, but pattern typechecked to:\n{actual}");
        }
        expected.assert_eq(&actual);
    }

    #[test]
    fn accepts_int_literal_on_int() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::Int,
            "-1",
            expect![[r#"
                -1
            "#]],
        );
    }

    #[test]
    fn accepts_string_literal_with_escape_on_string() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::String,
            r#""a\nb""#,
            expect![[r#"
                "a\nb"
            "#]],
        );
    }

    #[test]
    fn rejects_string_literal_on_int() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::Int,
            r#""a""#,
            expect![[r#"
                error: Pattern does not match type Int
                "a"
                ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_int_literal_on_float() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::Float,
            "1",
            expect![[r#"
                error: Pattern does not match type Float
                1
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_string_literal_with_invalid_escape() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::String,
            r#""a\qb""#,
            expect![[r#"
                error: Invalid escape sequence '\q'
                "a\qb"
                  ^^
            "#]],
        );
    }

    #[test]
    fn accepts_wildcard_on_record() {
        accept(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String)]),
            Ty::named("Item"),
            "_",
            expect![[r#"
                _
            "#]],
        );
    }

    #[test]
    fn accepts_binding_on_record() {
        accept(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String)]),
            Ty::named("Item"),
            "x",
            expect![[r#"
                x
                x: Item
            "#]],
        );
    }

    #[test]
    fn accepts_true_on_bool() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::Bool,
            "true",
            expect![[r#"
                true
            "#]],
        );
    }

    #[test]
    fn accepts_false_on_bool() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::Bool,
            "false",
            expect![[r#"
                false
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_binding() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::option(Ty::Int),
            "Some(x)",
            expect![[r#"
                Some(x)
                x: Int
            "#]],
        );
    }

    #[test]
    fn accepts_none() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::option(Ty::Int),
            "None",
            expect![[r#"
                None
            "#]],
        );
    }

    #[test]
    fn accepts_nested_some() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::option(Ty::option(Ty::Bool)),
            "Some(Some(x))",
            expect![[r#"
                Some(Some(x))
                x: Bool
            "#]],
        );
    }

    #[test]
    fn accepts_unit_enum_variant() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            Ty::named("Color"),
            "Color::Green",
            expect![[r#"
                Color::Green
            "#]],
        );
    }

    #[test]
    fn accepts_enum_variant_with_fields() {
        accept(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Bool)])]),
            Ty::named("Point"),
            "Point::XY {x: a, y: _}",
            expect![[r#"
                Point::XY {x: a, y: _}
                a: Int
            "#]],
        );
    }

    #[test]
    fn accepts_enum_variant_with_fields_out_of_order() {
        accept(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Bool)])]),
            Ty::named("Point"),
            "Point::XY {y: b, x: a}",
            expect![[r#"
                Point::XY {y: b, x: a}
                b: Bool
                a: Int
            "#]],
        );
    }

    #[test]
    fn accepts_record_with_fields() {
        accept(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String), ("count", Ty::Int)]),
            Ty::named("Item"),
            "Item {label: l, count: c}",
            expect![[r#"
                Item {label: l, count: c}
                l: String
                c: Int
            "#]],
        );
    }

    #[test]
    fn accepts_record_nested_in_enum_variant() {
        accept(
            TypeRegistryBuilder::new()
                .record("Item", [("count", Ty::option(Ty::Int))])
                .enum_("Slot", [("Full", vec![("item", Ty::named("Item"))])]),
            Ty::named("Slot"),
            "Slot::Full {item: Item {count: Some(c)}}",
            expect![[r#"
                Slot::Full {item: Item {count: Some(c)}}
                c: Int
            "#]],
        );
    }

    #[test]
    fn accepts_tuple() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::Int, Ty::Bool]),
            "(a, true)",
            expect![[r#"
                (a, true)
                a: Int
            "#]],
        );
    }

    #[test]
    fn accepts_nested_tuple() {
        accept(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::tuple([Ty::Int, Ty::String]), Ty::option(Ty::Bool)]),
            "((a, b), Some(c))",
            expect![[r#"
                ((a, b), Some(c))
                a: Int
                b: String
                c: Bool
            "#]],
        );
    }

    #[test]
    fn rejects_enum_pattern_naming_an_undefined_enum() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            Ty::named("Color"),
            "Colour::Red",
            expect![[r#"
                error: Type 'Colour' is not defined
                Colour::Red
                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_naming_an_undefined_record() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String)]),
            Ty::named("Item"),
            "Column {label: l}",
            expect![[r#"
                error: Type 'Column' is not defined
                Column {label: l}
                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_unknown_field() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Outcome",
                [
                    ("Success", vec![("value", Ty::Int)]),
                    ("Failure", vec![("message", Ty::String)]),
                ],
            ),
            Ty::named("Outcome"),
            "Outcome::Success {unknown: v}",
            expect![[r#"
                error: Unknown field 'unknown' in enum variant 'Outcome::Success'
                Outcome::Success {unknown: v}
                                  ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_unknown_field_after_valid_field() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            Ty::named("Point"),
            "Point::XY {x: a, unknown: b}",
            expect![[r#"
                error: Unknown field 'unknown' in enum variant 'Point::XY'
                Point::XY {x: a, unknown: b}
                                 ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_two_unknown_fields() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            Ty::named("Point"),
            "Point::XY {foo: a, bar: b}",
            expect![[r#"
                error: Unknown field 'foo' in enum variant 'Point::XY'
                Point::XY {foo: a, bar: b}
                           ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_missing_field_in_pattern() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            Ty::named("Point"),
            "Point::XY {x: a}",
            expect![[r#"
                error: Enum variant 'Point::XY' is missing fields: y
                Point::XY {x: a}
                ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_missing_two_fields_in_pattern() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Point",
                [("XYZ", vec![("x", Ty::Int), ("y", Ty::Int), ("z", Ty::Int)])],
            ),
            Ty::named("Point"),
            "Point::XYZ {x: a}",
            expect![[r#"
                error: Enum variant 'Point::XYZ' is missing fields: y, z
                Point::XYZ {x: a}
                ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_no_parens_when_fields_expected() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            Ty::named("Point"),
            "Point::XY",
            expect![[r#"
                error: Enum variant 'Point::XY' is missing fields: x, y
                Point::XY
                ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_fields_provided_to_unit_variant() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Maybe",
                [("Just", vec![("value", Ty::Int)]), ("Nothing", vec![])],
            ),
            Ty::named("Maybe"),
            "Maybe::Nothing {value: v}",
            expect![[r#"
                error: Unknown field 'value' in enum variant 'Maybe::Nothing'
                Maybe::Nothing {value: v}
                                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_validation_undefined_enum_variant() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            Ty::named("Color"),
            "Color::Blue",
            expect![[r#"
                error: Variant 'Blue' is not defined in enum 'Color'
                Color::Blue
                ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_undefined_enum_variant_with_fields() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            Ty::named("Point"),
            "Point::XYZ {x: a, y: b}",
            expect![[r#"
                error: Variant 'XYZ' is not defined in enum 'Point'
                Point::XYZ {x: a, y: b}
                ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_validation_record_missing_fields() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String), ("count", Ty::Int)]),
            Ty::named("Item"),
            "Item {label: l}",
            expect![[r#"
                error: Record 'Item' is missing fields: count
                Item {label: l}
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_duplicate_field_in_pattern() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String), ("count", Ty::Int)]),
            Ty::named("Item"),
            "Item {label: _, label: _}",
            expect![[r#"
                error: Duplicate field 'label' in record 'Item'
                Item {label: _, label: _}
                                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_duplicate_field_in_pattern() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            Ty::named("Point"),
            "Point::XY {x: _, x: _}",
            expect![[r#"
                error: Duplicate field 'x' in enum variant 'Point::XY'
                Point::XY {x: _, x: _}
                                 ^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_binding_a_name_twice() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::Bool, Ty::Bool]),
            "(x, x)",
            expect![[r#"
                error: Variable x is bound more than once in the pattern
                (x, x)
                    ^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_pattern_binding_a_name_twice() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Point",
                [("XY", vec![("x", Ty::Int), ("y", Ty::option(Ty::Int))])],
            ),
            Ty::named("Point"),
            "Point::XY {x: a, y: Some(a)}",
            expect![[r#"
                error: Variable a is bound more than once in the pattern
                Point::XY {x: a, y: Some(a)}
                                         ^
            "#]],
        );
    }

    #[test]
    fn rejects_validation_record_unknown_field() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String)]),
            Ty::named("Item"),
            "Item {size: s}",
            expect![[r#"
                error: Unknown field 'size' in record 'Item'
                Item {size: s}
                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_validation_bool_pattern_on_enum() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            Ty::named("Color"),
            "true",
            expect![[r#"
                error: Pattern does not match type Color
                true
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_validation_option_pattern_on_enum() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            Ty::named("Color"),
            "Some(v)",
            expect![[r#"
                error: Pattern does not match type Color
                Some(v)
                ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_validation_nested_option_wrong_inner_type() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::option(Ty::Bool),
            "Some(Some(v))",
            expect![[r#"
                error: Pattern does not match type Bool
                Some(Some(v))
                     ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_with_too_many_elements() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::Bool, Ty::Bool]),
            "(a, b, c)",
            expect![[r#"
                error: Pattern does not match type Tuple[Bool, Bool]
                (a, b, c)
                ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_with_too_few_elements() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::Bool, Ty::Bool]),
            "(a,)",
            expect![[r#"
                error: Pattern does not match type Tuple[Bool, Bool]
                (a,)
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_with_wrong_element_type() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::Bool, Ty::Int]),
            "(true, None)",
            expect![[r#"
                error: Pattern does not match type Int
                (true, None)
                       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_on_record() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String)]),
            Ty::named("Item"),
            "(label,)",
            expect![[r#"
                error: Pattern does not match type Item
                (label,)
                ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_on_tuple() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String)]),
            Ty::tuple([Ty::String]),
            "Item {label}",
            expect![[r#"
                error: Pattern does not match type Tuple[String]
                Item {label}
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_field_pattern_of_wrong_type() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String), ("count", Ty::Int)]),
            Ty::named("Item"),
            "Item {label: _, count: Some(c)}",
            expect![[r#"
                error: Pattern does not match type Int
                Item {label: _, count: Some(c)}
                                       ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_binding_a_name_twice() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::String), ("count", Ty::Int)]),
            Ty::named("Item"),
            "Item {label: a, count: a}",
            expect![[r#"
                error: Variable a is bound more than once in the pattern
                Item {label: a, count: a}
                                       ^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_pattern_on_record() {
        reject(
            TypeRegistryBuilder::new()
                .record("Item", [("label", Ty::String)])
                .enum_unit("Color", ["Red", "Green"]),
            Ty::named("Item"),
            "Color::Red",
            expect![[r#"
                error: Pattern does not match type Item
                Color::Red
                ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_on_enum() {
        reject(
            TypeRegistryBuilder::new()
                .record("Item", [("label", Ty::String)])
                .enum_unit("Color", ["Red", "Green"]),
            Ty::named("Color"),
            "Item {label: l}",
            expect![[r#"
                error: Pattern does not match type Color
                Item {label: l}
                ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_bool_pattern_on_option() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::option(Ty::Bool),
            "true",
            expect![[r#"
                error: Pattern does not match type Option[Bool]
                true
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_none_pattern_on_bool() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::Bool,
            "None",
            expect![[r#"
                error: Pattern does not match type Bool
                None
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_on_option() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::option(Ty::Int),
            "(a,)",
            expect![[r#"
                error: Pattern does not match type Option[Int]
                (a,)
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_nested_tuple_pattern_with_wrong_length() {
        reject(
            TypeRegistryBuilder::new(),
            Ty::tuple([Ty::tuple([Ty::Int, Ty::Int]), Ty::Bool]),
            "((a,), b)",
            expect![[r#"
                error: Pattern does not match type Tuple[Int, Int]
                ((a,), b)
                 ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_pattern_in_enum_field_with_wrong_length() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Point",
                [("XY", vec![("xy", Ty::tuple([Ty::Int, Ty::Int]))])],
            ),
            Ty::named("Point"),
            "Point::XY {xy: (a, b, c)}",
            expect![[r#"
                error: Pattern does not match type Tuple[Int, Int]
                Point::XY {xy: (a, b, c)}
                               ^^^^^^^^^
            "#]],
        );
    }
}
