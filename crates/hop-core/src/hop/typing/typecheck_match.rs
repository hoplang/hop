use super::context::Context;
use super::r#type::Type;
use super::typecheck_expr::typecheck_expr;
use super::typecheck_pattern::typecheck_pattern;
use crate::hop::parsing::{ParsedExpr, ParsedMatchArm};
use crate::hop::typing::TypedExpr;
use crate::hop::typing::compile_match::{MatchErrorSite, compile_match};
use crate::hop::typing::type_error::{TypeError, TypeErrorKind, TypeMismatchContext};
use crate::hover_annotation::HoverAnnotation;

pub fn typecheck_match(
    subject: &ParsedExpr,
    arms: &[ParsedMatchArm],
    expected_type: Option<&Type>,
    cx: &mut Context<'_>,
) -> Option<TypedExpr> {
    let typed_subject = typecheck_expr(subject, None, cx)?;

    let subject_type = typed_subject.typ();
    if !subject_type.is_matchable() {
        cx.errors.push(TypeError::new(
            TypeErrorKind::MatchNotImplementedForType {
                found: subject_type,
            },
            subject.range().clone(),
        ));
        return None;
    }
    let Type::Data(subject_type) = subject_type else {
        unreachable!("Html is not matchable")
    };
    let mut typed_patterns = Vec::with_capacity(arms.len());
    let mut typed_bodies = Vec::with_capacity(arms.len());
    let mut result_type: Option<Type> = None;

    let uses_before = cx.scope.html_uses();
    let mut uses_after = uses_before.clone();
    for arm in arms {
        cx.scope.set_html_uses(&uses_before);
        let mut bindings = Vec::new();
        // The body of an arm whose pattern does not typecheck is skipped,
        // since the variables the pattern binds are unknown
        let Some(typed_pattern) = typecheck_pattern(
            &arm.pattern,
            &subject_type,
            cx.type_env,
            cx.registry,
            &mut bindings,
            cx.definition_links,
            cx.errors,
        ) else {
            continue;
        };
        typed_patterns.push(typed_pattern);

        let mut arm_ok = true;
        let mut pushed = 0;
        for (name, typ, range) in bindings {
            if cx
                .scope
                .push(name.clone(), typ.clone(), range.clone(), cx.errors)
            {
                cx.annotations.push(HoverAnnotation::VarName {
                    range,
                    typ,
                    var_name: name,
                });
                pushed += 1;
            } else {
                arm_ok = false;
            }
        }

        // Use the expected type as context for every arm, falling back to
        // the first arm's type when there is no expected type
        let typed_body = typecheck_expr(&arm.body, expected_type.or(result_type.as_ref()), cx);

        for _ in 0..pushed {
            cx.scope.pop(cx.errors);
        }
        for name in cx.scope.html_uses() {
            if !uses_after.contains(&name) {
                uses_after.push(name);
            }
        }

        let Some(typed_body) = typed_body else {
            continue;
        };
        let body_type = typed_body.typ();

        match &result_type {
            None => {
                result_type = Some(body_type);
            }
            Some(expected) => {
                if body_type != *expected {
                    cx.errors.push(TypeError::new(
                        TypeErrorKind::TypeMismatch {
                            context: TypeMismatchContext::MatchArm,
                            expected: expected.clone(),
                            found: body_type,
                        },
                        arm.body.range().clone(),
                    ));
                    arm_ok = false;
                }
            }
        }

        if arm_ok {
            typed_bodies.push(typed_body);
        }
    }
    cx.scope.set_html_uses(&uses_after);

    // Exhaustiveness and reachability are only checked when every pattern
    // typechecks, so that pattern indices line up with the arms
    let compiles = if typed_patterns.len() == arms.len() {
        match compile_match(cx.registry, &typed_patterns, subject_type) {
            Ok(_) => true,
            Err(error) => {
                let range = match error.site {
                    MatchErrorSite::Subject => subject.range(),
                    MatchErrorSite::Pattern(index) => arms[index].pattern.range(),
                };
                cx.errors.push(TypeError::new(*error.kind, range.clone()));
                false
            }
        }
    } else {
        false
    };
    if !compiles || typed_bodies.len() != arms.len() {
        return None;
    }
    let typ = result_type?;

    Some(TypedExpr::Match {
        subject: Box::new(typed_subject),
        arms: typed_patterns.into_iter().zip(typed_bodies).collect(),
        typ,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::document::DocumentCursor;
    use crate::document_annotator::DocumentAnnotator;
    use crate::hop::parsing::parse_expr;
    use crate::hop::typing::surroundings::{Mode, Position, Surroundings};
    use crate::hop::typing::test_module_builder::TestModuleBuilder;
    use crate::hop::typing::type_registry_builder::{Ty, TypeRegistryBuilder, test_module};
    use crate::symbols::var_name::VarName;
    use expect_test::{Expect, expect};
    use indoc::indoc;

    fn check(
        module: impl Into<TestModuleBuilder>,
        env_vars: &[(&str, Ty)],
        expr_str: &str,
    ) -> (String, bool) {
        let module = module.into().build();

        let type_env = module.type_env();

        let decl_range = DocumentCursor::new(test_module(), String::new()).eof_range();
        let mut env = module.scope();
        for (var_name, ty) in env_vars {
            env.push(
                VarName::parse(var_name).unwrap(),
                ty.clone().into(),
                decl_range.clone(),
                &mut Vec::new(),
            );
        }

        let mut asset_references = Vec::new();

        let mut iter = DocumentCursor::new(test_module(), expr_str.to_string());
        let mut comments = Vec::new();
        let mut errors = Vec::new();
        let expr =
            parse_expr(&mut iter, &mut comments, &mut errors).expect("Failed to parse expression");
        let ParsedExpr::Match { subject, arms, .. } = &expr else {
            panic!("expected a match expression");
        };

        let mut annotations = Vec::new();
        let mut definition_links = Vec::new();

        let mut type_errors = Vec::new();
        match typecheck_match(
            subject,
            arms,
            None,
            &mut Context {
                type_env: &type_env,
                registry: module.registry(),
                enclosing_rest: None,
                scope: &mut env,
                surroundings: &mut Surroundings::new(Mode::Outside(Position::PureFn)),
                generic_calls: &mut Vec::new(),
                errors: &mut type_errors,
                annotations: &mut annotations,
                definition_links: &mut definition_links,
                asset_references: &mut asset_references,
            },
        ) {
            Some(typed_expr) if type_errors.is_empty() => (typed_expr.typ().to_string(), true),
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
        env_vars: &[(&str, Ty)],
        expr_str: &str,
        expected: Expect,
    ) {
        let (actual, ok) = check(module, env_vars, expr_str);
        if !ok {
            panic!("expected expression to typecheck, got error:\n{actual}");
        }
        expected.assert_eq(&actual);
    }

    fn reject(
        module: impl Into<TestModuleBuilder>,
        env_vars: &[(&str, Ty)],
        expr_str: &str,
        expected: Expect,
    ) {
        let (actual, ok) = check(module, env_vars, expr_str);
        if ok {
            panic!("expected a type error, but expression typechecked to: {actual}");
        }
        expected.assert_eq(&actual);
    }

    #[test]
    fn rejects_match_with_no_arms() {
        reject(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                }
            "#},
            expect![[r#"
                error: Match expression must have at least one arm
                match flag {
                      ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_all_variants() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    Color::Red => "red",
                    Color::Green => "green",
                    Color::Blue => "blue",
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn accepts_match_expression_returning_int() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Size", ["Small", "Medium", "Large"]),
            &[("size", Ty::named("Size"))],
            indoc! {"
                match size {
                    Size::Small => 1,
                    Size::Medium => 2,
                    Size::Large => 3,
                }
            "},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_match_expression_returning_bool() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Status", ["Active", "Inactive"]),
            &[("status", Ty::named("Status"))],
            indoc! {"
                match status {
                    Status::Active => true,
                    Status::Inactive => false,
                }
            "},
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_match_on_non_enum() {
        reject(
            TypeRegistryBuilder::new(),
            &[("ratio", Ty::Float)],
            indoc! {r#"
                match ratio {
                    Color::Red => "red",
                }
            "#},
            expect![[r#"
                error: Match is not implemented for type Float
                match ratio {
                      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_mismatched_arm_types() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    Color::Red => "red",
                    Color::Green => 42,
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                    Color::Green => 42,
                                    ^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_wrong_enum_in_pattern() {
        reject(
            TypeRegistryBuilder::new()
                .enum_unit("Color", ["Red", "Green"])
                .enum_unit("Size", ["Small", "Large"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    Color::Red => 0,
                    Size::Small => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Color
                    Size::Small => 1,
                    ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_undefined_variant_in_pattern() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    Color::Red => 0,
                    Color::Yellow => 1,
                }
            "#},
            expect![[r#"
                error: Variant 'Yellow' is not defined in enum 'Color'
                    Color::Yellow => 1,
                    ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_field_access_subject() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive"])
                .record("User", [("status", Ty::named("Status"))]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user.status {
                    Status::Active => "active",
                    Status::Inactive => "inactive",
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn accepts_match_with_complex_arm_bodies() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive"])
                .record(
                    "User",
                    [("name", Ty::String), ("status", Ty::named("Status"))],
                ),
            &[("user", Ty::named("User"))],
            indoc! {"
                match user.status {
                    Status::Active => user.name.concat(user.name),
                    Status::Inactive => user.name.concat(user.name),
                }
            "},
            expect!["String"],
        );
    }

    #[test]
    fn accepts_match_with_single_variant_enum() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Unit", ["Value"]),
            &[("unit", Ty::named("Unit"))],
            indoc! {r#"
                match unit {
                    Unit::Value => "value",
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn accepts_match_with_wildcard_pattern() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    Color::Red => 0,
                    _ => 1,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_match_with_only_wildcard() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    _ => "any color",
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                match color {
                      ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_wildcard_at_end() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive", "Pending", "Archived"]),
            &[("status", Ty::named("Status"))],
            indoc! {"
                match status {
                    Status::Active => 1,
                    Status::Inactive => 2,
                    _ => 0,
                }
            "},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_bool_match_with_both_values() {
        accept(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    true => 1,
                    false => 0,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_bool_match_with_wildcard() {
        accept(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    true => 1,
                    _ => 0,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_bool_match_with_only_wildcard() {
        reject(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    _ => "always",
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                match flag {
                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_pattern_in_bool_match() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red"]),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    Color::Red => "red",
                    false => "no",
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Bool
                    Color::Red => "red",
                    ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_bool_pattern_in_enum_match() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    true => 0,
                    Color::Green => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Color
                    true => 0,
                    ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_option_match_with_some_and_none() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    Some(_) => 0,
                    None    => 1,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_option_match_returning_int() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::String))],
            indoc! {"
                match opt {
                    Some(_) => 1,
                    None    => 0,
                }
            "},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_option_match_with_wildcard() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Bool))],
            indoc! {r#"
                match opt {
                    Some(_) => 0,
                    _       => 1,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_option_match_with_only_wildcard() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    _ => "always this",
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                match opt {
                      ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_option_match_with_specific_some_and_wildcard() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Bool))],
            indoc! {"
                match opt {
                    Some(true) => 0,
                    _          => 1,
                }
            "},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_exhaustive_nested_option_match() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::option(Ty::Int)))],
            indoc! {r#"
                match opt {
                    Some(Some(_)) => 0,
                    Some(None)    => 1,
                    None          => 2,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_exhaustive_nested_option_match_with_literal_subject() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            indoc! {r#"
                match Some(Some(10)) {
                    Some(Some(_)) => 0,
                    Some(None)    => 1,
                    None          => 2,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_option_match_with_mismatched_arm_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {"
                match opt {
                    Some(_) => 42,
                    None    => true,
                }
            "},
            expect![[r#"
                error: Expected Int got Bool
                    None    => true,
                               ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_pattern_in_option_match() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    Color::Red => 0,
                    None       => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Option[Int]
                    Color::Red => 0,
                    ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_bool_pattern_in_option_match() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    true => 0,
                    None => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Option[Int]
                    true => 0,
                    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_option_pattern_in_enum_match() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    Some(_)      => 0,
                    Color::Green => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Color
                    Some(_)      => 0,
                    ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_option_pattern_in_bool_match() {
        reject(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    Some(_) => 0,
                    false   => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Bool
                    Some(_) => 0,
                    ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_nested_option_pattern_when_inner_type_is_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Bool))],
            indoc! {r#"
                match opt {
                    Some(None) => 0,
                    None       => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Bool
                    Some(None) => 0,
                         ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_option_match_with_nested_enum() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("opt", Ty::option(Ty::named("Color")))],
            indoc! {r#"
                match opt {
                    Some(Color::Red)   => "red",
                    Some(Color::Green) => "green",
                    Some(Color::Blue)  => "blue",
                    None               => "none",
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn rejects_deeply_nested_option_pattern_when_inner_type_is_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Bool))],
            indoc! {r#"
                match opt {
                    Some(Some(_)) => 0,
                    None          => 1,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Bool
                    Some(Some(_)) => 0,
                         ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_binding_pattern_in_bool_match() {
        accept(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    x => x,
                }
            "#},
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_binding_pattern_in_enum_match() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color"))],
            indoc! {r#"
                match color {
                    x => x,
                }
            "#},
            expect!["Color"],
        );
    }

    #[test]
    fn accepts_binding_pattern_in_option_match() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    x => x,
                }
            "#},
            expect!["Option[Int]"],
        );
    }

    #[test]
    fn accepts_binding_pattern_inside_some() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    Some(x) => x,
                    None    => 0,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_binding_pattern_in_arithmetic() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    Some(x) => x + 1,
                    None    => 0,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_binding_pattern_returning_option() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    Some(x) => Some(x + 1),
                    None    => None,
                }
            "#},
            expect!["Option[Int]"],
        );
    }

    #[test]
    fn accepts_binding_pattern_as_catchall() {
        accept(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    true  => false,
                    other => other,
                }
            "#},
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_unused_binding() {
        reject(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            indoc! {r#"
                match flag {
                    x => 42,
                }
            "#},
            expect![[r#"
                warning: Unused variable x
                    x => 42,
                    ^
            "#]],
        );
    }

    #[test]
    fn rejects_unused_binding_inside_some() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::Int))],
            indoc! {r#"
                match opt {
                    Some(x) => 0,
                    None    => 1,
                }
            "#},
            expect![[r#"
                warning: Unused variable x
                    Some(x) => 0,
                         ^
            "#]],
        );
    }

    #[test]
    fn accepts_binding_inside_nested_some() {
        accept(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::option(Ty::Int)))],
            indoc! {r#"
                match opt {
                    Some(Some(x)) => x,
                    Some(None)    => 0,
                    None          => 0,
                }
            "#},
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_unused_binding_inside_nested_some() {
        reject(
            TypeRegistryBuilder::new(),
            &[("opt", Ty::option(Ty::option(Ty::Int)))],
            indoc! {r#"
                match opt {
                    Some(Some(x)) => 0,
                    Some(None)    => 1,
                    None          => 2,
                }
            "#},
            expect![[r#"
                warning: Unused variable x
                    Some(Some(x)) => 0,
                              ^
            "#]],
        );
    }

    #[test]
    fn accepts_record_match_with_all_fields() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: n, age: _} => n,
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn rejects_record_match_with_wildcard_fields() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: _, age: _} => "matched",
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                match user {
                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_match_with_nested_wildcard_fields() {
        reject(
            TypeRegistryBuilder::new()
                .record("Role", [("title", Ty::String), ("salary", Ty::Int)])
                .record(
                    "User",
                    [("role", Ty::named("Role")), ("created_at", Ty::Int)],
                ),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {role: Role {title: _, salary: _}, created_at: _} => "matched",
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                match user {
                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_match_with_nested_wildcard_fields_followed_by_wildcard() {
        reject(
            TypeRegistryBuilder::new()
                .record("Role", [("title", Ty::String), ("salary", Ty::Int)])
                .record(
                    "User",
                    [("role", Ty::named("Role")), ("created_at", Ty::Int)],
                ),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {role: Role {title: _, salary: _}, created_at: _} => 0,
                    _ => 1,
                }
            "#},
            expect![[r#"
                error: Unreachable pattern _
                    _ => 1,
                    ^
            "#]],
        );
    }

    #[test]
    fn accepts_record_match_with_nested_enum_pattern() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive"])
                .record(
                    "User",
                    [("name", Ty::String), ("status", Ty::named("Status"))],
                ),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: n, status: Status::Active}   => n,
                    User {name: _, status: Status::Inactive} => "inactive",
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn rejects_record_match_with_missing_fields() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: n} => n,
                }
            "#},
            expect![[r#"
                error: Record 'User' is missing fields: age
                    User {name: n} => n,
                    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_match_with_unknown_field() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: n, email: e} => n,
                }
            "#},
            expect![[r#"
                error: Unknown field 'email' in record 'User'
                    User {name: n, email: e} => n,
                                   ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_match_with_wrong_record_type() {
        reject(
            TypeRegistryBuilder::new()
                .record("User", [("name", Ty::String)])
                .record("Admin", [("name", Ty::String)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    Admin {name: n} => n,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type User
                    Admin {name: n} => n,
                    ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unused_binding_in_record_pattern() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: n, age: a} => "hello",
                }
            "#},
            expect![[r#"
                warning: Unused variable n
                    User {name: n, age: a} => "hello",
                                ^

                warning: Unused variable a
                    User {name: n, age: a} => "hello",
                                        ^
            "#]],
        );
    }

    #[test]
    fn accepts_record_match_with_nested_option_pattern() {
        accept(
            TypeRegistryBuilder::new().record(
                "User",
                [("name", Ty::String), ("email", Ty::option(Ty::String))],
            ),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User {name: _, email: Some(e)} => e,
                    User {name: n, email: None}    => n,
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn accepts_option_match_with_nested_record_pattern() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("maybe_user", Ty::option(Ty::named("User")))],
            indoc! {r#"
                match maybe_user {
                    Some(User {name: n, age: _}) => n,
                    None                        => "Default User",
                }
            "#},
            expect!["String"],
        );
    }

    #[test]
    fn accepts_option_of_record_match_with_some_and_none() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("maybe_user", Ty::option(Ty::named("User")))],
            indoc! {r#"
                match maybe_user {
                    Some(_) => "has user",
                    None    => "no user",
                }
            "#},
            expect!["String"],
        );
    }
}
