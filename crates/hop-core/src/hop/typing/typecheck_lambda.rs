use super::context::Context;
use std::collections::HashSet;

use super::resolve_type::resolve_type;
use super::surroundings::{Mode, Position};
use super::r#type::{DataType, FunctionType, Modifier, Type};
use super::typecheck_call::CallArguments;
use super::typecheck_expr::typecheck_expr;
use super::typed_expr::TypedExpr;
use crate::document::DocumentRange;
use crate::hop::parsing::{ParsedExpr, ParsedLambdaParameter, ParsedModifier, ParsedType};
use crate::hop::typing::type_error::{TypeError, TypeErrorKind, TypeMismatchContext};
use crate::hover_annotation::HoverAnnotation;
use crate::symbols::function_name::FunctionName;
use crate::symbols::var_name::VarName;

/// Check a lambda. A parameter without a type takes the type of its
/// position in the expected parameters, of which there must be as many as
/// the lambda has. The body runs once for each application, so it is
/// checked as a body that runs any number of times.
pub fn typecheck_lambda(
    declared: Option<ParsedModifier>,
    params: &[ParsedLambdaParameter],
    return_type: Option<&ParsedType>,
    body: &ParsedExpr,
    range: &DocumentRange,
    expected_params: Option<&[Type]>,
    expected_result: Option<&Type>,
    cx: &mut Context<'_>,
) -> Option<TypedExpr> {
    // A parameter without a type has no position to take it from when the
    // expected function type has another number of parameters.
    if let Some(expected) = expected_params
        && expected.len() != params.len()
        && params.iter().any(|param| param.var_type.is_none())
    {
        cx.errors.push(TypeError::new(
            TypeErrorKind::LambdaParameterCountMismatch {
                expected: expected.len(),
                found: params.len(),
            },
            range.clone(),
        ));
        return None;
    }
    let expected_params = expected_params.filter(|parameters| parameters.len() == params.len());

    let mut failed = false;
    let mut seen: HashSet<&VarName> = HashSet::new();
    let mut typed_params: Vec<(&ParsedLambdaParameter, Type)> = Vec::with_capacity(params.len());
    for (index, param) in params.iter().enumerate() {
        if let Some(name) = &param.var_name
            && !seen.insert(name)
        {
            cx.errors.push(TypeError::new(
                TypeErrorKind::DuplicateParameter { name: name.clone() },
                param.var_name_range.clone(),
            ));
            failed = true;
            continue;
        }
        let typ = match (&param.var_type, expected_params) {
            (Some(var_type), _) => {
                resolve_type(var_type, &cx.type_env.names, cx.definition_links, cx.errors)
            }
            (None, Some(expected)) => Some(expected[index].clone()),
            (None, None) => {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::LambdaParameterNeedsType {
                        name: param.name().to_string(),
                    },
                    param.var_name_range.clone(),
                ));
                None
            }
        };
        match typ {
            Some(typ) => typed_params.push((param, typ)),
            None => failed = true,
        }
    }
    // The body reads the parameters, so it is not checked without their
    // types.
    if failed {
        return None;
    }
    let declared_result = match return_type {
        Some(return_type) => {
            let resolved = resolve_type(
                return_type,
                &cx.type_env.names,
                cx.definition_links,
                cx.errors,
            );
            failed |= resolved.is_none();
            resolved
        }
        None => None,
    };
    let expected_result = declared_result.as_ref().or(expected_result);

    let outer = cx.surroundings.enter_lambda(
        match (declared, expected_result) {
            (Some(ParsedModifier::Mut), _) => Mode::Outside(Position::MutFn),
            (Some(ParsedModifier::State), _) => Mode::State,
            (Some(ParsedModifier::Test), _) => unreachable!("the parser has no test lambda"),
            (None, Some(Type::Html(_))) => Mode::Placed,
            (None, Some(Type::Data(_))) => Mode::Outside(Position::PureFn),
            (None, None) => Mode::Undecided,
        },
        cx.scope.variables_bound(),
    );
    let mut pushed = 0;
    for (param, typ) in &typed_params {
        let Some(name) = &param.var_name else {
            continue;
        };
        if cx.scope.push(
            name.clone(),
            typ.clone(),
            param.var_name_range.clone(),
            cx.errors,
        ) {
            cx.annotations.push(HoverAnnotation::VarName {
                range: param.var_name_range.clone(),
                typ: typ.clone(),
                var_name: name.clone(),
            });
            pushed += 1;
        } else {
            failed = true;
        }
    }
    let typed_body = typecheck_expr(body, expected_result, cx);
    for _ in 0..pushed {
        cx.scope.pop(cx.errors);
    }
    cx.surroundings.exit_lambda(
        outer,
        (typed_body.as_ref()).map(|typed_body| typed_body.typ() == Type::HTML),
        cx.errors,
    );

    let typed_body = typed_body?;
    if failed {
        return None;
    }
    let tail = match body {
        ParsedExpr::Block { block } => &*block.tail,
        body => body,
    };
    let body_type = typed_body.typ();
    if let Some(declared) = &declared_result
        && body_type != *declared
    {
        cx.errors.push(TypeError::new(
            TypeErrorKind::TypeMismatch {
                context: TypeMismatchContext::FunctionBody,
                expected: declared.clone(),
                found: body_type,
            },
            tail.range().clone(),
        ));
        return None;
    }

    let function = FunctionType {
        modifier: Modifier::of(declared),
        parameters: typed_params.iter().map(|(_, typ)| typ.clone()).collect(),
        result: Box::new(body_type),
    };
    if function.modifier == Modifier::Mut
        && !matches!(&*function.result, Type::Data(result) if cx.registry.is_data(result))
    {
        cx.errors.push(TypeError::new(
            TypeErrorKind::MutFunctionReturnsNonData {
                result: *function.result,
            },
            tail.range().clone(),
        ));
        return None;
    }
    Some(TypedExpr::Lambda {
        params: typed_params
            .into_iter()
            .map(|(param, typ)| (param.var_name.clone(), typ))
            .collect(),
        body: Box::new(typed_body),
        typ: Type::Data(DataType::Function(function)),
    })
}

/// Check an application of the function value bound to `callee`, which
/// takes its arguments by position, one for each parameter.
pub fn typecheck_apply(
    callee: VarName,
    function: FunctionType,
    arguments: CallArguments<'_>,
    report_range: &DocumentRange,
    cx: &mut Context<'_>,
) -> Option<TypedExpr> {
    let CallArguments::Positional(values) = arguments else {
        cx.errors.push(TypeError::new(
            TypeErrorKind::NamedArgumentsToFunctionValue { name: callee },
            report_range.clone(),
        ));
        return None;
    };
    if function.modifier == Modifier::Mut && !cx.surroundings.mutates() {
        cx.errors.push(TypeError::new(
            TypeErrorKind::MutCallOutsideMut,
            report_range.clone(),
        ));
        return None;
    }
    match function.modifier {
        Modifier::State if *function.result == Type::HTML => cx.surroundings.require_position(
            |position| TypeErrorKind::StateCallNotAllowed { position },
            report_range,
            cx.errors,
        ),
        Modifier::State => cx.surroundings.require_state(
            |position| TypeErrorKind::StateCallNotAllowed { position },
            report_range,
            cx.errors,
        ),
        Modifier::Pure if *function.result == Type::HTML => cx.surroundings.require_position(
            |position| TypeErrorKind::HtmlCallNotAllowed { position },
            report_range,
            cx.errors,
        ),
        Modifier::Pure | Modifier::Mut | Modifier::Test => {}
    }
    if values.len() != function.parameters.len() {
        cx.errors.push(TypeError::new(
            TypeErrorKind::FunctionArgumentCountMismatch {
                name: FunctionName::from(callee),
                expected: function.parameters.len().to_string(),
                found: values.len(),
            },
            report_range.clone(),
        ));
        return None;
    }
    let mut args = Vec::with_capacity(values.len());
    for (value, parameter) in values.iter().zip(&function.parameters) {
        let Some(arg) = typecheck_expr(value, Some(parameter), cx) else {
            continue;
        };
        let found = arg.typ();
        if found != *parameter {
            cx.errors.push(TypeError::new(
                TypeErrorKind::TypeMismatch {
                    context: TypeMismatchContext::FunctionArgument,
                    expected: parameter.clone(),
                    found,
                },
                value.range().clone(),
            ));
            continue;
        }
        args.push(arg);
    }
    if args.len() != values.len() {
        return None;
    }
    Some(TypedExpr::Apply {
        callee,
        args,
        typ: *function.result,
    })
}
