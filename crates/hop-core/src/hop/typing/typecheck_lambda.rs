use super::context::Context;

use super::resolve_type::resolve_type;
use super::surroundings::{Mode, Position};
use super::r#type::{DataType, FunctionType, Modifier, Type};
use super::typecheck_call::CallArguments;
use super::typecheck_expr::{push_bindings, typecheck_expr};
use super::typecheck_pattern::typecheck_irrefutable_pattern;
use super::typed_expr::TypedExpr;
use super::typed_pattern::TypedPattern;
use crate::document::DocumentRange;
use crate::hop::parsing::{
    ParsedExpr, ParsedLambdaParameter, ParsedModifier, ParsedPattern, ParsedType,
};
use crate::hop::typing::type_error::{TypeError, TypeErrorKind, TypeMismatchContext};
use crate::symbols::function_name::FunctionName;
use crate::symbols::var_name::VarName;

/// Check a lambda. A parameter without a type takes the type of its
/// position in the expected parameters, of which there must be as many as
/// the lambda has. The body runs once for each application, so it is
/// checked as a body that runs any number of times.
pub fn typecheck_lambda(
    declared: Option<&(ParsedModifier, DocumentRange)>,
    params: &[ParsedLambdaParameter],
    return_type: Option<&ParsedType>,
    body: &ParsedExpr,
    range: &DocumentRange,
    expected_params: Option<&[Type]>,
    expected_result: Option<&Type>,
    cx: &mut Context<'_>,
) -> Option<TypedExpr> {
    if let Some((modifier, modifier_range)) = declared
        && !cx.surroundings.interacts()
    {
        let kind = match modifier {
            ParsedModifier::Mut => Some(TypeErrorKind::MutLambdaOutsideStateFn),
            ParsedModifier::State => Some(TypeErrorKind::StateLambdaOutsideStateFn),
            ParsedModifier::Test => None,
        };
        if let Some(kind) = kind {
            cx.errors.push(TypeError::new(kind, modifier_range.clone()));
        }
    }
    let declared = declared.map(|(modifier, _)| *modifier);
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
    let mut bindings: Vec<(VarName, Type, DocumentRange)> = Vec::new();
    let mut typed_params: Vec<(TypedPattern, Type)> = Vec::with_capacity(params.len());
    for (index, param) in params.iter().enumerate() {
        let typ = match (&param.var_type, expected_params) {
            (Some(var_type), _) => {
                resolve_type(var_type, &cx.type_env.names, cx.definition_links, cx.errors)
            }
            (None, Some(expected)) => Some(expected[index].clone()),
            (None, None) => {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::LambdaParameterNeedsType {
                        name: param.pattern.to_string(),
                    },
                    param.pattern.range().clone(),
                ));
                None
            }
        };
        let Some(typ) = typ else {
            failed = true;
            continue;
        };
        if let (ParsedPattern::Wildcard { range }, Type::Html(_)) = (&param.pattern, &typ) {
            cx.errors
                .push(TypeError::new(TypeErrorKind::HtmlDiscarded, range.clone()));
        }
        let mut param_bindings = Vec::new();
        let Some(pattern) = typecheck_irrefutable_pattern(
            &param.pattern,
            &typ,
            TypeErrorKind::LambdaPatternRefutable,
            &mut param_bindings,
            cx,
        ) else {
            failed = true;
            continue;
        };
        for (name, typ, range) in param_bindings {
            if bindings.iter().any(|(bound, _, _)| *bound == name) {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::DuplicateParameter { name },
                    range,
                ));
                failed = true;
            } else {
                bindings.push((name, typ, range));
            }
        }
        typed_params.push((pattern, typ));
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
        match declared {
            Some(ParsedModifier::Mut) => Mode::Outside(Position::MutFn),
            Some(ParsedModifier::State) => Mode::State,
            Some(ParsedModifier::Test) => unreachable!("the parser has no test lambda"),
            None => Mode::Outside(Position::PureFn),
        },
        cx.scope.variables_bound(),
    );
    let pushed = push_bindings(bindings, cx);
    failed |= pushed.contains(&false);
    let typed_body = typecheck_expr(body, expected_result, cx);
    for _ in pushed.iter().filter(|pushed| **pushed) {
        cx.scope.pop(cx.errors);
    }
    cx.surroundings.exit_lambda(outer);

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
        && !matches!(&*function.result, Type::Data(result) if cx.registry.is_storable(result))
    {
        cx.errors.push(TypeError::new(
            TypeErrorKind::MutFunctionReturnsNonStorable {
                result: *function.result,
            },
            tail.range().clone(),
        ));
        return None;
    }
    if *function.result != Type::HTML
        && let Some((param, _)) = params
            .iter()
            .zip(&typed_params)
            .find(|(_, (_, typ))| *typ == Type::HTML)
    {
        cx.errors.push(TypeError::new(
            TypeErrorKind::HtmlParameterWithoutHtmlResult,
            param.pattern.range().clone(),
        ));
    }
    Some(TypedExpr::Lambda {
        params: typed_params,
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
    if function.modifier == Modifier::State && *function.result != Type::HTML {
        cx.surroundings.require_state(
            |position| TypeErrorKind::StateCallNotAllowed { position },
            report_range,
            cx.errors,
        );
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
