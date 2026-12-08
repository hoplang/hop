use std::collections::{HashMap, HashSet};

use super::resolve_type::{resolve_data_type, resolve_type};
use super::r#type::{DataType, FunctionType, Modifier, Type};
use super::type_env::{Name, NameKind};
use super::type_registry::{ResolvedType, TypeRegistry};
use super::typecheck_call::{Argument, CallArguments, Callee, NamedArgument, typecheck_call};
use super::typecheck_lambda::typecheck_lambda;
use super::typecheck_macro::{
    typecheck_assert, typecheck_assert_eq, typecheck_asset, typecheck_format, typecheck_join,
    typecheck_state,
};
use super::typecheck_markup::typecheck_markup;
use super::typecheck_match::typecheck_match;
use super::typecheck_pattern::typecheck_pattern;
use super::typed_pattern::TypedBinder;
use super::variable_scope::{Context, HtmlMisuse, Position, ScopeEntry, VariableScope};
use crate::asset_reference::AssetReference;
use crate::definition_link::DefinitionLink;
use crate::document::CheapString;
use crate::hop::parsing::{
    ParsedArguments, ParsedBinaryOp, ParsedBlock, ParsedExpr, ParsedNamedArgument, ParsedPattern,
    ParsedStatement, ParsedType, ParsedUnaryOp,
};
use crate::hop::typing::type_env::TypeEnv;
use crate::hop::typing::type_error::{TypeError, TypeErrorKind, TypeMismatchContext};
use crate::hop::typing::{
    TypedExpr, TypedLetBinding, TypedPattern, TypedRecordUpdateField, TypedStatement,
};
use crate::hover_annotation::HoverAnnotation;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::var_name::VarName;

pub fn not_equatable(typ: &Type, registry: &TypeRegistry) -> Option<TypeErrorKind> {
    let reason = match typ {
        Type::Data(data) => registry.inequatable_part(data).map(|part| match part {
            (_, part) if part == data => String::new(),
            (None, DataType::Float) => ", as it holds a Float".to_string(),
            (None, _) => ", as it holds a function".to_string(),
            (Some((record, field)), DataType::Float) => {
                format!(", as {}.{} holds a Float", record.as_str(), field.as_str())
            }
            (Some((record, field)), _) => format!(
                ", as {}.{} holds a function",
                record.as_str(),
                field.as_str()
            ),
        }),
        Type::Html(_) => Some(String::new()),
    }?;
    Some(TypeErrorKind::TypeIsNotEquatable {
        t: typ.clone(),
        reason,
    })
}

/// Resolve a parsed Expr to a typed Expr.
///
/// The optional `expected_type` is used for bidirectional type checking, allowing
/// empty arrays to infer their element type from context.
pub fn typecheck_expr(
    parsed_expr: &ParsedExpr,
    expected_type: Option<&Type>,
    forwarded_params: &[VarName],
    var_env: &mut VariableScope,
    type_env: &TypeEnv,
    registry: &TypeRegistry,
    annotations: &mut Vec<HoverAnnotation>,
    definition_links: &mut Vec<DefinitionLink>,
    asset_references: &mut Vec<AssetReference>,
    errors: &mut Vec<TypeError>,
) -> Option<TypedExpr> {
    match parsed_expr {
        ParsedExpr::Lambda {
            modifier,
            params,
            return_type,
            body,
            range,
        } => typecheck_lambda(
            modifier.as_ref().map(|(m, _)| *m),
            params,
            return_type.as_deref(),
            body,
            range,
            match expected_type {
                Some(Type::Data(DataType::Function(function))) => {
                    Some(function.parameters.as_slice())
                }
                _ => None,
            },
            match expected_type {
                Some(Type::Data(DataType::Function(function))) => Some(function.result.as_ref()),
                _ => None,
            },
            forwarded_params,
            var_env,
            type_env,
            registry,
            annotations,
            definition_links,
            asset_references,
            errors,
        ),
        ParsedExpr::Markup { markup } => {
            var_env.require(
                |_| false,
                |position| TypeErrorKind::MarkupNotAllowed { position },
                markup.range(),
                errors,
            );
            // Markup reported once is not reported again for its parts.
            let outer = var_env.set_context(Context::Render);
            let typed = typecheck_markup(
                markup,
                forwarded_params,
                registry,
                errors,
                var_env,
                type_env,
                annotations,
                definition_links,
                asset_references,
            );
            var_env.set_context(outer);
            typed
        }

        ParsedExpr::VariableReference {
            value: var_name, ..
        } => match var_env.lookup(var_name.as_str()) {
            Some(ScopeEntry::Variable(entry)) => {
                let typ = entry.typ.clone();
                annotations.push(HoverAnnotation::VarName {
                    range: parsed_expr.range().clone(),
                    typ: typ.clone(),
                    var_name: var_name.clone(),
                });
                definition_links.push(DefinitionLink {
                    use_range: parsed_expr.range().clone(),
                    definition_range: entry.range.clone(),
                });
                if typ == Type::HTML
                    && let Err(misuse) = var_env.use_html(var_name)
                {
                    let name = var_name.clone();
                    let kind = match misuse {
                        HtmlMisuse::Again => TypeErrorKind::HtmlUsedAgain { name },
                        HtmlMisuse::Outside(body) => TypeErrorKind::HtmlUsedOutside { name, body },
                    };
                    errors.push(TypeError::new(kind, parsed_expr.range().clone()));
                }
                Some(TypedExpr::Var {
                    value: var_name.clone(),
                    typ,
                })
            }
            Some(ScopeEntry::Function(entry)) => {
                definition_links.push(DefinitionLink {
                    use_range: parsed_expr.range().clone(),
                    definition_range: entry.range.clone(),
                });
                errors.push(TypeError::new(
                    TypeErrorKind::FunctionUsedAsValue {
                        name: var_name.clone(),
                    },
                    parsed_expr.range().clone(),
                ));
                None
            }
            None => {
                errors.push(TypeError::new(
                    TypeErrorKind::UndefinedVariable {
                        name: var_name.clone(),
                    },
                    parsed_expr.range().clone(),
                ));
                None
            }
        },
        ParsedExpr::BoolLiteral { value, .. } => Some(TypedExpr::BoolLiteral { value: *value }),
        ParsedExpr::StringLiteral { value, .. } => {
            let value = value
                .cook(&mut |ch, range| {
                    errors.push(TypeError::new(
                        TypeErrorKind::InvalidEscapeSequence { ch },
                        range,
                    ));
                })
                .unwrap_or_else(|| CheapString::new(String::new()));
            Some(TypedExpr::StringLiteral { value })
        }
        ParsedExpr::IntLiteral { value, .. } => Some(TypedExpr::IntLiteral { value: *value }),
        ParsedExpr::FloatLiteral { value, .. } => Some(TypedExpr::FloatLiteral { value: *value }),
        ParsedExpr::FieldAccess {
            record,
            field,
            range,
            ..
        } => {
            let typed_base = typecheck_expr(
                record,
                None,
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            )?;
            let base_type = typed_base.typ();

            match base_type.as_data().and_then(|data| registry.resolve(data)) {
                Some(ResolvedType::Record {
                    name: record_name,
                    fields,
                    ..
                }) => {
                    if let Some(record_field) =
                        fields.iter().find(|f| f.name.as_str() == field.as_str())
                    {
                        Some(TypedExpr::FieldAccess {
                            typ: Type::Data(record_field.typ.clone()),
                            record: Box::new(typed_base),
                            field: field.clone(),
                        })
                    } else {
                        errors.push(TypeError::new(
                            TypeErrorKind::FieldNotFoundInRecord {
                                field: field.clone(),
                                type_name: record_name.clone(),
                            },
                            range.clone(),
                        ));
                        None
                    }
                }
                _ => {
                    errors.push(TypeError::new(
                        TypeErrorKind::CannotUseAsRecord {
                            typ: typed_base.typ(),
                        },
                        record.range().clone(),
                    ));
                    None
                }
            }
        }
        ParsedExpr::Binary {
            left,
            operator,
            right,
            ..
        } => {
            let typed_left = typecheck_expr(
                left,
                None,
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            );
            // Equality checks the right operand against the left operand's type,
            // so `xs != []` reports that arrays are not comparable rather than
            // failing to infer the type of `[]`
            let left_hint = typed_left.as_ref().map(|typed| typed.typ());
            let typed_right = typecheck_expr(
                right,
                match operator {
                    ParsedBinaryOp::Eq | ParsedBinaryOp::NotEq => left_hint.as_ref(),
                    _ => None,
                },
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            );
            let (typed_left, typed_right) = (typed_left?, typed_right?);
            let left_type = typed_left.typ();
            let right_type = typed_right.typ();

            match operator {
                ParsedBinaryOp::Range | ParsedBinaryOp::RangeInclusive => {
                    for (found, bound) in [(left_type, left), (right_type, right)] {
                        if found != Type::INT {
                            errors.push(TypeError::new(
                                TypeErrorKind::TypeMismatch {
                                    context: TypeMismatchContext::RangeBound,
                                    expected: Type::INT,
                                    found,
                                },
                                bound.range().clone(),
                            ));
                        }
                    }
                    if typed_left.typ() != Type::INT || typed_right.typ() != Type::INT {
                        return None;
                    }
                    let (start, end) = (Box::new(typed_left), Box::new(typed_right));
                    Some(match operator {
                        ParsedBinaryOp::Range => TypedExpr::Range { start, end },
                        _ => TypedExpr::RangeInclusive { start, end },
                    })
                }
                ParsedBinaryOp::Eq | ParsedBinaryOp::NotEq => {
                    if let Some(error) = not_equatable(&left_type, registry) {
                        errors.push(TypeError::new(error, left.range().clone()));
                        return None;
                    }
                    let Type::Data(operand_type) = left_type.clone() else {
                        unreachable!("Html is not equatable");
                    };
                    if left_type != right_type {
                        errors.push(TypeError::new(
                            TypeErrorKind::CannotCompareTypes {
                                left: left_type,
                                right: right_type,
                            },
                            parsed_expr.range().clone(),
                        ));
                        return None;
                    }
                    let (left, right) = (Box::new(typed_left), Box::new(typed_right));
                    Some(match operator {
                        ParsedBinaryOp::Eq => TypedExpr::Equals {
                            left,
                            right,
                            operand_type,
                        },
                        ParsedBinaryOp::NotEq => TypedExpr::NotEquals {
                            left,
                            right,
                            operand_type,
                        },
                        _ => unreachable!(),
                    })
                }
                ParsedBinaryOp::LessThan
                | ParsedBinaryOp::GreaterThan
                | ParsedBinaryOp::LessThanOrEqual
                | ParsedBinaryOp::GreaterThanOrEqual => {
                    let Some(left_comparable) = left_type.as_comparable_type() else {
                        errors.push(TypeError::new(
                            TypeErrorKind::TypeIsNotComparable { t: left_type },
                            left.range().clone(),
                        ));
                        return None;
                    };
                    let Some(right_comparable) = right_type.as_comparable_type() else {
                        errors.push(TypeError::new(
                            TypeErrorKind::TypeIsNotComparable { t: right_type },
                            right.range().clone(),
                        ));
                        return None;
                    };
                    if left_comparable != right_comparable {
                        errors.push(TypeError::new(
                            TypeErrorKind::CannotCompareTypes {
                                left: left_type,
                                right: right_type,
                            },
                            parsed_expr.range().clone(),
                        ));
                        return None;
                    }
                    let (left, right) = (Box::new(typed_left), Box::new(typed_right));
                    Some(match operator {
                        ParsedBinaryOp::LessThan => TypedExpr::LessThan {
                            left,
                            right,
                            operand_type: left_comparable,
                        },
                        ParsedBinaryOp::GreaterThan => TypedExpr::GreaterThan {
                            left,
                            right,
                            operand_type: left_comparable,
                        },
                        ParsedBinaryOp::LessThanOrEqual => TypedExpr::LessThanOrEqual {
                            left,
                            right,
                            operand_type: left_comparable,
                        },
                        ParsedBinaryOp::GreaterThanOrEqual => TypedExpr::GreaterThanOrEqual {
                            left,
                            right,
                            operand_type: left_comparable,
                        },
                        _ => unreachable!(),
                    })
                }
                ParsedBinaryOp::LogicalAnd | ParsedBinaryOp::LogicalOr => {
                    if left_type != Type::BOOL || right_type != Type::BOOL {
                        let (found, range) = if left_type != Type::BOOL {
                            (left_type, left.range().clone())
                        } else {
                            (right_type, right.range().clone())
                        };
                        errors.push(TypeError::new(
                            TypeErrorKind::TypeMismatch {
                                context: match operator {
                                    ParsedBinaryOp::LogicalAnd => TypeMismatchContext::LogicalAnd,
                                    _ => TypeMismatchContext::LogicalOr,
                                },
                                expected: Type::BOOL,
                                found,
                            },
                            range,
                        ));
                        return None;
                    }
                    let (left, right) = (Box::new(typed_left), Box::new(typed_right));
                    Some(match operator {
                        ParsedBinaryOp::LogicalAnd => TypedExpr::BoolLogicalAnd { left, right },
                        _ => TypedExpr::BoolLogicalOr { left, right },
                    })
                }
                ParsedBinaryOp::Remainder => {
                    if left_type != Type::INT || right_type != Type::INT {
                        errors.push(TypeError::new(
                            TypeErrorKind::IncompatibleTypesForRemainder {
                                left_type,
                                right_type,
                            },
                            left.range().clone().to(right.range().clone()),
                        ));
                        return None;
                    }
                    Some(TypedExpr::IntRemainder {
                        left: Box::new(typed_left),
                        right: Box::new(typed_right),
                    })
                }
                ParsedBinaryOp::Plus
                | ParsedBinaryOp::Minus
                | ParsedBinaryOp::Multiply
                | ParsedBinaryOp::Divide => {
                    let operand_types =
                        match (left_type.as_numeric_type(), right_type.as_numeric_type()) {
                            _ if *operator == ParsedBinaryOp::Plus
                                && left_type == Type::STRING
                                && right_type == Type::STRING =>
                            {
                                return Some(TypedExpr::StringConcat {
                                    parts: vec![typed_left, typed_right],
                                });
                            }
                            (Some(left_numeric), Some(right_numeric))
                                if left_numeric == right_numeric =>
                            {
                                left_numeric
                            }
                            _ => {
                                errors.push(TypeError::new(
                                    match operator {
                                        ParsedBinaryOp::Plus => {
                                            TypeErrorKind::IncompatibleTypesForAddition {
                                                left_type,
                                                right_type,
                                            }
                                        }
                                        ParsedBinaryOp::Minus => {
                                            TypeErrorKind::IncompatibleTypesForSubtraction {
                                                left_type,
                                                right_type,
                                            }
                                        }
                                        ParsedBinaryOp::Multiply => {
                                            TypeErrorKind::IncompatibleTypesForMultiplication {
                                                left_type,
                                                right_type,
                                            }
                                        }
                                        _ => TypeErrorKind::IncompatibleTypesForDivision {
                                            left_type,
                                            right_type,
                                        },
                                    },
                                    left.range().clone().to(right.range().clone()),
                                ));
                                return None;
                            }
                        };
                    let (left, right) = (Box::new(typed_left), Box::new(typed_right));
                    Some(match operator {
                        ParsedBinaryOp::Plus => TypedExpr::NumericAdd {
                            left,
                            right,
                            operand_types,
                        },
                        ParsedBinaryOp::Minus => TypedExpr::NumericSubtract {
                            left,
                            right,
                            operand_types,
                        },
                        ParsedBinaryOp::Multiply => TypedExpr::NumericMultiply {
                            left,
                            right,
                            operand_types,
                        },
                        _ => TypedExpr::NumericDivide {
                            left,
                            right,
                            operand_types,
                        },
                    })
                }
            }
        }
        ParsedExpr::Unary {
            operator, operand, ..
        } => {
            let typed_operand = typecheck_expr(
                operand,
                None,
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            )?;
            match operator {
                ParsedUnaryOp::LogicalNot => {
                    if typed_operand.typ() != Type::BOOL {
                        errors.push(TypeError::new(
                            TypeErrorKind::TypeMismatch {
                                context: TypeMismatchContext::BoolNegation,
                                expected: Type::BOOL,
                                found: typed_operand.typ(),
                            },
                            operand.range().clone(),
                        ));
                        return None;
                    }
                    Some(TypedExpr::BoolNegation {
                        operand: Box::new(typed_operand),
                    })
                }
                ParsedUnaryOp::Minus => match typed_operand.typ().as_numeric_type() {
                    Some(operand_type) => Some(TypedExpr::NumericNegation {
                        operand: Box::new(typed_operand),
                        operand_type,
                    }),
                    None => {
                        errors.push(TypeError::new(
                            TypeErrorKind::NumericNegationTypeMismatch {
                                found: typed_operand.typ(),
                            },
                            operand.range().clone(),
                        ));
                        None
                    }
                },
            }
        }
        ParsedExpr::Array { elements, range } => {
            if elements.is_empty() {
                let elem_type = match expected_type {
                    Some(Type::Data(DataType::Array(elem))) => elem.clone(),
                    _ => {
                        errors.push(TypeError::new(
                            TypeErrorKind::CannotInferEmptyArrayType {},
                            range.clone(),
                        ));
                        return None;
                    }
                };
                Some(TypedExpr::Array {
                    elements: vec![],
                    typ: Type::Data(DataType::Array(elem_type)),
                })
            } else {
                let expected_elem_type: Option<Type> = match expected_type {
                    Some(Type::Data(DataType::Array(elem))) => {
                        Some(Type::Data(elem.as_ref().clone()))
                    }
                    _ => None,
                };
                let mut typed_elements = Vec::with_capacity(elements.len());
                let first_typed = typecheck_expr(
                    &elements[0],
                    expected_elem_type.as_ref(),
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                );
                let first_type = first_typed.as_ref().map(|typed| typed.typ());
                typed_elements.extend(first_typed);
                // Check that all elements have the same type
                // Use first element's type as context for subsequent elements
                let elem_context = expected_elem_type.as_ref().or(first_type.as_ref());
                for element in elements.iter().skip(1) {
                    let Some(typed_element) = typecheck_expr(
                        element,
                        elem_context,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    ) else {
                        continue;
                    };
                    let element_type = typed_element.typ();
                    if let Some(first_type) = &first_type {
                        if element_type != *first_type {
                            errors.push(TypeError::new(
                                TypeErrorKind::TypeMismatch {
                                    context: TypeMismatchContext::ArrayElement,
                                    expected: first_type.clone(),
                                    found: element_type,
                                },
                                element.range().clone(),
                            ));
                            continue;
                        }
                    }
                    typed_elements.push(typed_element);
                }
                if typed_elements.len() != elements.len() {
                    return None;
                }
                let elem_type = match first_type? {
                    Type::Data(elem_type) => elem_type,
                    Type::Html(_) => {
                        errors.push(TypeError::new(
                            TypeErrorKind::HtmlInsideType,
                            elements[0].range().clone(),
                        ));
                        return None;
                    }
                };
                Some(TypedExpr::Array {
                    elements: typed_elements,
                    typ: Type::array(elem_type),
                })
            }
        }
        ParsedExpr::Tuple { elements, .. } => {
            let expected_element_types: Option<Vec<Type>> = match expected_type {
                Some(Type::Data(DataType::Tuple(element_types)))
                    if element_types.len() == elements.len() =>
                {
                    Some(element_types.iter().cloned().map(Type::Data).collect())
                }
                _ => None,
            };
            let mut typed_elements = Vec::with_capacity(elements.len());
            for (index, element) in elements.iter().enumerate() {
                let Some(typed_element) = typecheck_expr(
                    element,
                    expected_element_types.as_ref().map(|types| &types[index]),
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                ) else {
                    continue;
                };
                typed_elements.push(typed_element);
            }
            if typed_elements.len() != elements.len() {
                return None;
            }
            let mut element_types = Vec::with_capacity(elements.len());
            for (typed_element, element) in typed_elements.iter().zip(elements) {
                match typed_element.typ() {
                    Type::Data(element_type) => element_types.push(element_type),
                    Type::Html(_) => errors.push(TypeError::new(
                        TypeErrorKind::HtmlInsideType,
                        element.range().clone(),
                    )),
                }
            }
            if element_types.len() != elements.len() {
                return None;
            }
            Some(TypedExpr::Tuple {
                elements: typed_elements,
                typ: Type::Data(DataType::Tuple(element_types)),
            })
        }
        ParsedExpr::Record {
            type_name,
            type_name_range,
            fields,
            spread,
            range,
        } => {
            let Some(Name {
                kind: NameKind::Type(record_type),
                definition_range: def_range,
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
            let def_range = def_range.clone();
            let record_data = record_type.clone();
            let record_type = Type::Data(record_data.clone());

            annotations.push(HoverAnnotation::TypeName {
                range: type_name_range.clone(),
                typ: record_type.clone(),
                type_name: type_name.clone(),
            });
            definition_links.push(DefinitionLink {
                use_range: type_name_range.clone(),
                definition_range: def_range,
            });

            let Some(ResolvedType::Record {
                fields: record_fields,
                ..
            }) = registry.resolve(&record_data)
            else {
                errors.push(TypeError::new(
                    TypeErrorKind::UndefinedType {
                        type_name: type_name.clone(),
                    },
                    type_name_range.clone(),
                ));
                return None;
            };

            let expected_fields = record_fields
                .iter()
                .map(|field| (field.name.clone(), Type::Data(field.typ.clone())))
                .collect::<HashMap<_, _>>();

            // The spread subject must have exactly the record type being
            // constructed. If it doesn't, we bail out before checking the
            // explicit fields.
            let typed_spread = match spread {
                Some(subject) => {
                    let typed_subject = typecheck_expr(
                        subject,
                        Some(&record_type),
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    )?;
                    let subject_type = typed_subject.typ();
                    if subject_type != record_type {
                        errors.push(TypeError::new(
                            TypeErrorKind::TypeMismatch {
                                context: TypeMismatchContext::RecordSpread,
                                expected: record_type.clone(),
                                found: subject_type,
                            },
                            subject.range().clone(),
                        ));
                        return None;
                    }
                    Some(typed_subject)
                }
                None => None,
            };

            let mut typed_fields = Vec::new();
            let mut provided_fields = HashSet::new();

            for field in fields {
                let Some(field_type) = expected_fields.get(&field.name) else {
                    errors.push(TypeError::new(
                        TypeErrorKind::RecordUnknownField {
                            field_name: field.name.clone(),
                            type_name: type_name.clone(),
                        },
                        field.name_range.clone(),
                    ));
                    continue;
                };

                if !provided_fields.insert(field.name.clone()) {
                    errors.push(TypeError::new(
                        TypeErrorKind::RecordDuplicateField {
                            field_name: field.name.clone(),
                            type_name: type_name.clone(),
                        },
                        field.name_range.clone(),
                    ));
                    continue;
                }

                let Some(typed_value) = typecheck_expr(
                    &field.value,
                    Some(field_type),
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                ) else {
                    continue;
                };
                let actual_type = typed_value.typ();

                if actual_type != *field_type {
                    errors.push(TypeError::new(
                        TypeErrorKind::TypeMismatch {
                            context: TypeMismatchContext::RecordField,
                            expected: field_type.clone(),
                            found: actual_type,
                        },
                        field.value.range().clone(),
                    ));
                    continue;
                }

                typed_fields.push((field.name.clone(), typed_value));
            }

            // The record expressions below assume every explicit field
            // was typechecked.
            if typed_fields.len() != fields.len() {
                return None;
            }

            let Some(typed_spread) = typed_spread else {
                let missing_fields = record_fields
                    .iter()
                    .filter(|field| !provided_fields.contains(&field.name))
                    .map(|field| field.name.clone())
                    .collect::<Vec<_>>();
                if !missing_fields.is_empty() {
                    errors.push(TypeError::new(
                        TypeErrorKind::RecordMissingFields {
                            type_name: type_name.clone(),
                            missing_fields,
                        },
                        range.clone(),
                    ));
                    return None;
                }

                return Some(TypedExpr::Record {
                    type_name: type_name.clone(),
                    fields: typed_fields,
                    typ: record_type,
                });
            };

            // Lay out the fields in declaration order, marking those the
            // spread fills in.
            let mut explicit: HashMap<FieldName, TypedExpr> = typed_fields.into_iter().collect();
            let all_fields = record_fields
                .iter()
                .map(|record_field| {
                    let field = match explicit.remove(&record_field.name) {
                        Some(value) => TypedRecordUpdateField::Explicit(value),
                        None => {
                            TypedRecordUpdateField::FromBase(Type::Data(record_field.typ.clone()))
                        }
                    };
                    (record_field.name.clone(), field)
                })
                .collect();

            Some(TypedExpr::RecordUpdate {
                type_name: type_name.clone(),
                base: Box::new(typed_spread),
                fields: all_fields,
                typ: record_type,
            })
        }
        ParsedExpr::Enum {
            type_name,
            variant_name,
            fields,
            constructor_range,
            type_name_range,
            range,
        } => {
            let Some(Name {
                kind: NameKind::Type(enum_type),
                definition_range: def_range,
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
            let def_range = def_range.clone();
            let enum_data = enum_type.clone();
            let enum_type = Type::Data(enum_data.clone());

            annotations.push(HoverAnnotation::TypeName {
                range: constructor_range.clone(),
                typ: enum_type.clone(),
                type_name: type_name.clone(),
            });
            definition_links.push(DefinitionLink {
                use_range: type_name_range.clone(),
                definition_range: def_range,
            });

            let Some(ResolvedType::Enum { variants, .. }) = registry.resolve(&enum_data) else {
                errors.push(TypeError::new(
                    TypeErrorKind::UndefinedType {
                        type_name: type_name.clone(),
                    },
                    type_name_range.clone(),
                ));
                return None;
            };
            let variant_fields = match variants
                .iter()
                .find(|variant| variant.name.as_str() == variant_name.as_str())
            {
                Some(variant) => variant.fields.clone(),
                None => {
                    errors.push(TypeError::new(
                        TypeErrorKind::UndefinedEnumVariant {
                            type_name: type_name.clone(),
                            variant_name: variant_name.clone(),
                        },
                        range.clone(),
                    ));
                    return None;
                }
            };

            let typed_fields = {
                let mut typed_fields = Vec::new();
                let mut provided_field_names: HashSet<FieldName> = HashSet::new();

                for field in fields {
                    let expected_field = variant_fields
                        .iter()
                        .find(|f| f.name.as_str() == field.name.as_str());

                    match expected_field {
                        Some(expected_field) => {
                            if !provided_field_names.insert(field.name.clone()) {
                                errors.push(TypeError::new(
                                    TypeErrorKind::EnumVariantDuplicateField {
                                        type_name: type_name.clone(),
                                        variant_name: variant_name.clone(),
                                        field_name: field.name.clone(),
                                    },
                                    field.name_range.clone(),
                                ));
                                continue;
                            }

                            let expected_type = Type::Data(expected_field.typ.clone());
                            let Some(typed_field_expr) = typecheck_expr(
                                &field.value,
                                Some(&expected_type),
                                forwarded_params,
                                var_env,
                                type_env,
                                registry,
                                annotations,
                                definition_links,
                                asset_references,
                                errors,
                            ) else {
                                continue;
                            };

                            let actual_type = typed_field_expr.typ();
                            if actual_type != expected_type {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TypeMismatch {
                                        context: TypeMismatchContext::EnumVariantField,
                                        expected: expected_type,
                                        found: actual_type,
                                    },
                                    field.value.range().clone(),
                                ));
                                continue;
                            }

                            typed_fields.push((field.name.clone(), typed_field_expr));
                        }
                        None => {
                            errors.push(TypeError::new(
                                TypeErrorKind::EnumVariantUnknownField {
                                    type_name: type_name.clone(),
                                    variant_name: variant_name.clone(),
                                    field_name: field.name.clone(),
                                },
                                field.name_range.clone(),
                            ));
                        }
                    }
                }

                if typed_fields.len() != fields.len() {
                    return None;
                }

                let missing_fields: Vec<FieldName> = variant_fields
                    .iter()
                    .filter(|f| !provided_field_names.contains(&f.name))
                    .map(|f| f.name.clone())
                    .collect();
                if !missing_fields.is_empty() {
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

                typed_fields
            };

            Some(TypedExpr::Enum {
                type_name: type_name.clone(),
                variant_name: variant_name.clone(),
                fields: typed_fields,
                typ: enum_type,
            })
        }
        ParsedExpr::Option { value, range } => match value {
            Some(inner_expr) => {
                let expected_inner_type: Option<Type> = match expected_type {
                    Some(Type::Data(DataType::Option(elem))) => {
                        Some(Type::Data(elem.as_ref().clone()))
                    }
                    _ => None,
                };
                let typed_inner = typecheck_expr(
                    inner_expr,
                    expected_inner_type.as_ref(),
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                )?;
                let inner_type = match typed_inner.typ() {
                    Type::Data(inner_type) => inner_type,
                    Type::Html(_) => {
                        errors.push(TypeError::new(
                            TypeErrorKind::HtmlInsideType,
                            inner_expr.range().clone(),
                        ));
                        return None;
                    }
                };
                Some(TypedExpr::Option {
                    value: Some(Box::new(typed_inner)),
                    typ: Type::option(inner_type),
                })
            }
            None => {
                let elem_type = match expected_type {
                    Some(Type::Data(DataType::Option(elem))) => elem.clone(),
                    _ => {
                        errors.push(TypeError::new(
                            TypeErrorKind::CannotInferNoneType {},
                            range.clone(),
                        ));
                        return None;
                    }
                };
                Some(TypedExpr::Option {
                    value: None,
                    typ: Type::Data(DataType::Option(elem_type)),
                })
            }
        },
        ParsedExpr::Block { block } => typecheck_block(
            block,
            expected_type,
            forwarded_params,
            var_env,
            type_env,
            registry,
            annotations,
            definition_links,
            asset_references,
            errors,
        ),
        ParsedExpr::Match { subject, arms, .. } => typecheck_match(
            subject,
            arms,
            expected_type,
            forwarded_params,
            var_env,
            type_env,
            registry,
            annotations,
            definition_links,
            asset_references,
            errors,
        ),
        ParsedExpr::For {
            var_name,
            var_name_range,
            source,
            key,
            body,
            ..
        } => {
            let typed_array = typecheck_expr(
                source,
                None,
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            )?;
            let array_type = typed_array.typ();
            let element_type = match &array_type {
                Type::Data(DataType::Array(inner)) => Type::Data(inner.as_ref().clone()),
                _ => {
                    errors.push(TypeError::new(
                        TypeErrorKind::IterateeTypeMismatch { found: array_type },
                        source.range().clone(),
                    ));
                    return None;
                }
            };
            // The loop variable is only bound when it is not discarded by `_`.
            let pushed = if let (Some(var_name), Some(var_name_range)) = (var_name, var_name_range)
            {
                match var_env.push(
                    var_name.clone(),
                    element_type.clone(),
                    var_name_range.clone(),
                ) {
                    Ok(_) => {
                        annotations.push(HoverAnnotation::VarName {
                            range: var_name_range.clone(),
                            typ: element_type,
                            var_name: var_name.clone(),
                        });
                        true
                    }
                    Err(_) => {
                        errors.push(TypeError::new(
                            TypeErrorKind::VariableAlreadyDefined {
                                name: var_name.clone(),
                            },
                            var_name_range.clone(),
                        ));
                        false
                    }
                }
            } else {
                false
            };
            let typed_key = key.as_ref().map(|key| {
                let outer = var_env.set_context(Context::Outside(Position::Key));
                let typed_key = typecheck_expr(
                    key,
                    None,
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                );
                var_env.set_context(outer);
                let typed_key = typed_key?;
                let key_type = typed_key.typ();
                if key_type != Type::INT && key_type != Type::STRING {
                    errors.push(TypeError::new(
                        TypeErrorKind::KeyTypeMismatch { found: key_type },
                        key.range().clone(),
                    ));
                    return None;
                }
                Some(typed_key)
            });
            var_env.require(
                |_| false,
                |position| TypeErrorKind::MarkupNotAllowed { position },
                parsed_expr.range(),
                errors,
            );
            let outer = var_env.set_context(Context::Render);
            var_env.enter_loop();
            let typed_body = typecheck_block(
                body,
                Some(&Type::HTML),
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            );
            var_env.exit_loop();
            var_env.set_context(outer);
            if pushed {
                let (name, entry) = var_env.pop();
                if !entry.accessed {
                    errors.push(TypeError::new(
                        TypeErrorKind::UnusedVariable { var_name: name },
                        entry.range,
                    ));
                }
            }
            let typed_body = typed_body?;
            let body_type = typed_body.typ();
            if body_type != Type::HTML {
                errors.push(TypeError::new(
                    TypeErrorKind::TypeMismatch {
                        context: TypeMismatchContext::ForBody,
                        expected: Type::HTML,
                        found: body_type,
                    },
                    body.tail.range().clone(),
                ));
                return None;
            }
            let key = match typed_key {
                Some(typed_key) => Some(Box::new(typed_key?)),
                None => None,
            };
            Some(TypedExpr::For {
                var_name: var_name.clone(),
                array: Box::new(typed_array),
                key,
                body: Box::new(typed_body),
                typ: Type::HTML,
            })
        }
        ParsedExpr::Macro {
            name,
            subject_range,
            args,
            range,
            ..
        } => {
            let (annotation, typed) = match name.as_str() {
                "join" => (
                    HoverAnnotation::Join {
                        range: subject_range.clone(),
                    },
                    typecheck_join(
                        args,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    ),
                ),
                "format" => (
                    HoverAnnotation::Format {
                        range: subject_range.clone(),
                    },
                    typecheck_format(
                        args,
                        range,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    ),
                ),
                "asset" => (
                    HoverAnnotation::Asset {
                        range: subject_range.clone(),
                    },
                    typecheck_asset(args, range, asset_references, errors),
                ),
                "state" => {
                    return typecheck_state(
                        args,
                        subject_range,
                        range,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    );
                }
                "assert" => {
                    return typecheck_assert(
                        args,
                        subject_range,
                        range,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    );
                }
                "assert_eq" => {
                    return typecheck_assert_eq(
                        args,
                        subject_range,
                        range,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    );
                }
                _ => {
                    errors.push(TypeError::new(
                        TypeErrorKind::UnknownMacro { name: name.clone() },
                        subject_range.clone(),
                    ));
                    return None;
                }
            };
            annotations.push(annotation);
            typed
        }
        ParsedExpr::MethodCall {
            receiver,
            method,
            method_range,
            args,
            range,
        } => {
            let typed_receiver = typecheck_expr(
                receiver,
                None,
                forwarded_params,
                var_env,
                type_env,
                registry,
                annotations,
                definition_links,
                asset_references,
                errors,
            )?;
            let receiver_type = typed_receiver.typ();
            if let Type::Data(DataType::Named {
                module,
                name: type_name,
            }) = &receiver_type
            {
                let function_name =
                    FunctionName::new(CheapString::new(method.as_str().to_string()))
                        .expect("a method name is a function name");
                return typecheck_call(
                    Callee::Function {
                        owner: Some((module.clone(), type_name.clone())),
                        name: &function_name,
                        name_range: method_range,
                        report_range: range,
                        self_argument: Some(Box::new(typed_receiver)),
                    },
                    CallArguments::Positional(args),
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                );
            }
            let (arity, arg_type) = match (&receiver_type, method.as_str()) {
                (Type::Data(DataType::Option(inner)), "unwrap_or") => {
                    (1, Some(Type::Data(inner.as_ref().clone())))
                }
                (Type::Data(DataType::Array(_)), "get") => (1, Some(Type::INT)),
                (Type::Data(DataType::Array(_)), "concat") => (1, Some(receiver_type.clone())),
                (Type::Data(DataType::Array(_)), "slice") => (2, Some(Type::INT)),
                (Type::Data(DataType::Array(element)), "filter" | "all" | "any" | "find") => (
                    1,
                    Some(Type::Data(DataType::Function(FunctionType {
                        modifier: Modifier::Pure,
                        parameters: vec![Type::Data(element.as_ref().clone())],
                        result: Box::new(Type::BOOL),
                    }))),
                ),
                (Type::Data(DataType::Int), "is_multiple_of") => (1, Some(Type::INT)),
                (Type::Data(DataType::Array(_) | DataType::Option(_)), "map") => (1, None),
                _ => (0, None),
            };
            let mut typed_args = Vec::with_capacity(args.len());
            for arg in args {
                let typed = match (&receiver_type, method.as_str(), arg) {
                    (
                        Type::Data(DataType::Array(element) | DataType::Option(element)),
                        "map",
                        ParsedExpr::Lambda {
                            modifier,
                            params,
                            return_type,
                            body,
                            range,
                        },
                    ) => typecheck_lambda(
                        modifier.as_ref().map(|(m, _)| *m),
                        params,
                        return_type.as_deref(),
                        body,
                        range,
                        Some(&[Type::Data(element.as_ref().clone())]),
                        None,
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    ),
                    _ => typecheck_expr(
                        arg,
                        arg_type.as_ref(),
                        forwarded_params,
                        var_env,
                        type_env,
                        registry,
                        annotations,
                        definition_links,
                        asset_references,
                        errors,
                    ),
                };
                typed_args.push(typed);
            }
            let (annotation, typed) = match (&receiver_type, method.as_str()) {
                (Type::Data(DataType::Array(_)), "len") => (
                    HoverAnnotation::ArrayLength {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::ArrayLength {
                        array: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Array(_)), "is_empty") => (
                    HoverAnnotation::ArrayIsEmpty {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::ArrayIsEmpty {
                        array: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Array(element)), "get") => {
                    let typed = match (args.as_slice(), typed_args.pop().flatten()) {
                        ([index], Some(typed_index)) => {
                            if typed_index.typ() != Type::INT {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TypeMismatch {
                                        context: TypeMismatchContext::MethodArgument,
                                        expected: Type::INT,
                                        found: typed_index.typ(),
                                    },
                                    index.range().clone(),
                                ));
                                None
                            } else {
                                Some(TypedExpr::ArrayGet {
                                    array: Box::new(typed_receiver),
                                    index: Box::new(typed_index),
                                    typ: Type::Data(DataType::Option(element.clone())),
                                })
                            }
                        }
                        _ => None,
                    };
                    (
                        HoverAnnotation::ArrayGet {
                            range: method_range.clone(),
                        },
                        typed,
                    )
                }
                (Type::Data(DataType::Array(_)), "concat") => {
                    let typed = match (args.as_slice(), typed_args.pop().flatten()) {
                        ([other], Some(typed_other)) => {
                            if typed_other.typ() != receiver_type {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TypeMismatch {
                                        context: TypeMismatchContext::MethodArgument,
                                        expected: receiver_type.clone(),
                                        found: typed_other.typ(),
                                    },
                                    other.range().clone(),
                                ));
                                None
                            } else {
                                Some(TypedExpr::ArrayConcat {
                                    left: Box::new(typed_receiver),
                                    right: Box::new(typed_other),
                                })
                            }
                        }
                        _ => None,
                    };
                    (
                        HoverAnnotation::ArrayConcat {
                            range: method_range.clone(),
                        },
                        typed,
                    )
                }
                (Type::Data(DataType::Array(_)), "slice") => {
                    let typed_end = typed_args.pop().flatten();
                    let typed_start = typed_args.pop().flatten();
                    let typed = match (args.as_slice(), typed_start, typed_end) {
                        ([start, end], Some(typed_start), Some(typed_end)) => {
                            let mut well_typed = true;
                            for (arg, typed) in [(start, &typed_start), (end, &typed_end)] {
                                if typed.typ() != Type::INT {
                                    errors.push(TypeError::new(
                                        TypeErrorKind::TypeMismatch {
                                            context: TypeMismatchContext::MethodArgument,
                                            expected: Type::INT,
                                            found: typed.typ(),
                                        },
                                        arg.range().clone(),
                                    ));
                                    well_typed = false;
                                }
                            }
                            well_typed.then(|| TypedExpr::ArraySlice {
                                array: Box::new(typed_receiver),
                                start: Box::new(typed_start),
                                end: Box::new(typed_end),
                            })
                        }
                        _ => None,
                    };
                    (
                        HoverAnnotation::ArraySlice {
                            range: method_range.clone(),
                        },
                        typed,
                    )
                }
                (Type::Data(DataType::Array(element)), "filter" | "all" | "any" | "find") => {
                    let expected = arg_type
                        .clone()
                        .expect("filter, all, any and find take a function");
                    let typed = match (args.as_slice(), typed_args.pop().flatten()) {
                        ([f], Some(typed_f)) => {
                            if typed_f.typ() != expected {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TypeMismatch {
                                        context: TypeMismatchContext::MethodArgument,
                                        expected,
                                        found: typed_f.typ(),
                                    },
                                    f.range().clone(),
                                ));
                                None
                            } else {
                                let array = Box::new(typed_receiver);
                                let f = Box::new(typed_f);
                                Some(match method.as_str() {
                                    "all" => TypedExpr::ArrayAll { array, f },
                                    "any" => TypedExpr::ArrayAny { array, f },
                                    "find" => TypedExpr::ArrayFind {
                                        array,
                                        f,
                                        typ: Type::Data(DataType::Option(element.clone())),
                                    },
                                    _ => TypedExpr::ArrayFilter { array, f },
                                })
                            }
                        }
                        _ => None,
                    };
                    let range = method_range.clone();
                    let annotation = match method.as_str() {
                        "all" => HoverAnnotation::ArrayAll { range },
                        "any" => HoverAnnotation::ArrayAny { range },
                        "find" => HoverAnnotation::ArrayFind { range },
                        _ => HoverAnnotation::ArrayFilter { range },
                    };
                    (annotation, typed)
                }
                (
                    Type::Data(container @ (DataType::Array(element) | DataType::Option(element))),
                    "map",
                ) => {
                    let parameter = Type::Data(element.as_ref().clone());
                    let typed = match (args.as_slice(), typed_args.pop().flatten()) {
                        ([f], Some(typed_f)) => {
                            let found = typed_f.typ();
                            match &found {
                                Type::Data(DataType::Function(function))
                                    if function.parameters == [parameter.clone()] =>
                                {
                                    match (function.modifier, function.result.as_ref()) {
                                        (_, Type::Html(_)) => {
                                            errors.push(TypeError::new(
                                                TypeErrorKind::HtmlInsideType,
                                                f.range().clone(),
                                            ));
                                            None
                                        }
                                        (Modifier::Pure, Type::Data(result)) => {
                                            let result = Box::new(result.clone());
                                            Some(match container {
                                                DataType::Array(_) => TypedExpr::ArrayMap {
                                                    array: Box::new(typed_receiver),
                                                    f: Box::new(typed_f),
                                                    typ: Type::Data(DataType::Array(result)),
                                                },
                                                _ => TypedExpr::OptionMap {
                                                    option: Box::new(typed_receiver),
                                                    f: Box::new(typed_f),
                                                    typ: Type::Data(DataType::Option(result)),
                                                },
                                            })
                                        }
                                        _ => {
                                            errors.push(TypeError::new(
                                                TypeErrorKind::ExpectedFunctionOf {
                                                    parameter,
                                                    found,
                                                },
                                                f.range().clone(),
                                            ));
                                            None
                                        }
                                    }
                                }
                                _ => {
                                    errors.push(TypeError::new(
                                        TypeErrorKind::ExpectedFunctionOf { parameter, found },
                                        f.range().clone(),
                                    ));
                                    None
                                }
                            }
                        }
                        _ => None,
                    };
                    let range = method_range.clone();
                    let annotation = match container {
                        DataType::Array(_) => HoverAnnotation::ArrayMap { range },
                        _ => HoverAnnotation::OptionMap { range },
                    };
                    (annotation, typed)
                }
                (Type::Data(DataType::Array(element)), "enumerate") => (
                    HoverAnnotation::ArrayEnumerate {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::ArrayEnumerate {
                        array: Box::new(typed_receiver),
                        typ: Type::Data(DataType::Array(Box::new(DataType::Tuple(vec![
                            DataType::Int,
                            element.as_ref().clone(),
                        ])))),
                    }),
                ),
                (Type::Data(DataType::Int), "to_string") => (
                    HoverAnnotation::IntToString {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::IntToString {
                        value: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Int), "to_float") => (
                    HoverAnnotation::IntToFloat {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::IntToFloat {
                        value: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Int), "is_multiple_of") => {
                    let typed = match (args.as_slice(), typed_args.pop().flatten()) {
                        ([divisor], Some(typed_divisor)) => {
                            if typed_divisor.typ() != Type::INT {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TypeMismatch {
                                        context: TypeMismatchContext::MethodArgument,
                                        expected: Type::INT,
                                        found: typed_divisor.typ(),
                                    },
                                    divisor.range().clone(),
                                ));
                                None
                            } else {
                                Some(TypedExpr::IntIsMultipleOf {
                                    value: Box::new(typed_receiver),
                                    divisor: Box::new(typed_divisor),
                                })
                            }
                        }
                        _ => None,
                    };
                    (
                        HoverAnnotation::IntIsMultipleOf {
                            range: method_range.clone(),
                        },
                        typed,
                    )
                }
                (Type::Data(DataType::Float), "to_int") => (
                    HoverAnnotation::FloatToInt {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::FloatToInt {
                        value: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::String), "is_empty") => (
                    HoverAnnotation::StringIsEmpty {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::StringIsEmpty {
                        string: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Option(_)), "is_some") => (
                    HoverAnnotation::OptionIsSome {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::OptionIsSome {
                        option: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Option(_)), "is_none") => (
                    HoverAnnotation::OptionIsNone {
                        range: method_range.clone(),
                    },
                    Some(TypedExpr::OptionIsNone {
                        option: Box::new(typed_receiver),
                    }),
                ),
                (Type::Data(DataType::Option(inner)), "unwrap_or") => {
                    let typed = match (args.as_slice(), typed_args.pop().flatten()) {
                        ([default], Some(typed_default)) => {
                            if typed_default.typ() != Type::Data(inner.as_ref().clone()) {
                                errors.push(TypeError::new(
                                    TypeErrorKind::TypeMismatch {
                                        context: TypeMismatchContext::MethodArgument,
                                        expected: Type::Data(inner.as_ref().clone()),
                                        found: typed_default.typ(),
                                    },
                                    default.range().clone(),
                                ));
                                None
                            } else {
                                Some(TypedExpr::OptionUnwrapOr {
                                    option: Box::new(typed_receiver),
                                    default: Box::new(typed_default),
                                    typ: Type::Data(inner.as_ref().clone()),
                                })
                            }
                        }
                        _ => None,
                    };
                    (
                        HoverAnnotation::OptionUnwrapOr {
                            range: method_range.clone(),
                        },
                        typed,
                    )
                }
                _ => {
                    errors.push(TypeError::new(
                        TypeErrorKind::MethodNotAvailable {
                            method: method.clone(),
                            typ: receiver_type,
                        },
                        range.clone(),
                    ));
                    return None;
                }
            };
            annotations.push(annotation);
            if args.len() != arity {
                let error_range = match (args.first(), args.last()) {
                    (Some(first), Some(last)) => first.range().clone().to(last.range().clone()),
                    _ => range.clone(),
                };
                errors.push(TypeError::new(
                    TypeErrorKind::MethodArgumentCountMismatch {
                        method: method.clone(),
                        expected: arity,
                        found: args.len(),
                    },
                    error_range,
                ));
                return None;
            }
            typed
        }
        ParsedExpr::Call {
            name,
            name_range,
            args,
            range,
        }
        | ParsedExpr::AssociatedCall {
            name,
            name_range,
            args,
            range,
            ..
        } => typecheck_call(
            Callee::Function {
                owner: match parsed_expr {
                    ParsedExpr::AssociatedCall {
                        type_name,
                        type_name_range,
                        ..
                    } => {
                        let DataType::Named { module, name } = resolve_data_type(
                            &ParsedType::Named {
                                name: type_name.clone(),
                                range: type_name_range.clone(),
                            },
                            &type_env.names,
                            definition_links,
                            errors,
                        )?
                        else {
                            unreachable!("a type name resolves to a named type");
                        };
                        Some((module, name))
                    }
                    _ => None,
                },
                name,
                name_range,
                report_range: range,
                self_argument: None,
            },
            match args {
                ParsedArguments::Positional(values) => CallArguments::Positional(values),
                ParsedArguments::Named(named) => CallArguments::Named {
                    arguments: named
                        .iter()
                        .filter_map(|arg| match arg {
                            ParsedNamedArgument::Value {
                                name,
                                name_range,
                                value,
                            } => Some(NamedArgument {
                                name: name.clone(),
                                range: name_range.clone(),
                                argument: Argument::Expression(value),
                            }),
                            ParsedNamedArgument::Spread { .. } => None,
                        })
                        .collect(),
                    spread: named.iter().find_map(|arg| match arg {
                        ParsedNamedArgument::Spread { name, .. } => Some(name.clone()),
                        ParsedNamedArgument::Value { .. } => None,
                    }),
                },
            },
            forwarded_params,
            var_env,
            type_env,
            registry,
            annotations,
            definition_links,
            asset_references,
            errors,
        ),
    }
}

/// Typecheck a block: its `let` statements in order, each in scope for
/// the ones after it and for the tail. A statement whose type is unknown
/// ends the check, and the statements after it and the tail are not
/// checked. A block without statements is its tail.
pub fn typecheck_block(
    block: &ParsedBlock,
    expected_type: Option<&Type>,
    forwarded_params: &[VarName],
    var_env: &mut VariableScope,
    type_env: &TypeEnv,
    registry: &TypeRegistry,
    annotations: &mut Vec<HoverAnnotation>,
    definition_links: &mut Vec<DefinitionLink>,
    asset_references: &mut Vec<AssetReference>,
    errors: &mut Vec<TypeError>,
) -> Option<TypedExpr> {
    enum Checked {
        Let(TypedPattern, Option<TypedExpr>, Vec<bool>),
        Expr(Option<TypedExpr>),
    }
    let mut checked = Vec::new();
    let mut complete = true;
    for statement in &block.statements {
        let binding = match statement {
            ParsedStatement::Let(binding) => binding,
            ParsedStatement::Expr { expr, range } => {
                if !var_env.mutates() && !var_env.tests() {
                    errors.push(TypeError::new(
                        TypeErrorKind::StatementOutsideMut,
                        range.clone(),
                    ));
                }
                let typed = typecheck_expr(
                    expr,
                    None,
                    forwarded_params,
                    var_env,
                    type_env,
                    registry,
                    annotations,
                    definition_links,
                    asset_references,
                    errors,
                );
                checked.push(Checked::Expr(typed));
                continue;
            }
        };
        let declared_type = match &binding.var_type {
            Some(parsed_type) => {
                match resolve_type(parsed_type, &type_env.names, definition_links, errors) {
                    Some(declared) => Some(declared),
                    None => {
                        complete = false;
                        break;
                    }
                }
            }
            None => None,
        };
        let typed_value = typecheck_expr(
            &binding.value_expr,
            declared_type.as_ref(),
            forwarded_params,
            var_env,
            type_env,
            registry,
            annotations,
            definition_links,
            asset_references,
            errors,
        );
        let binding_type = match (&declared_type, &typed_value) {
            (Some(declared), _) => declared.clone(),
            (None, Some(typed_value)) => typed_value.typ(),
            (None, None) => {
                complete = false;
                break;
            }
        };
        // A name binds a value of any type. Any other pattern takes data
        // apart, and must match every value and bind a name.
        let mut bindings = Vec::new();
        let typed_pattern = match &binding.pattern {
            ParsedPattern::Binding { name, range } => {
                bindings.push((name.clone(), binding_type.clone(), range.clone()));
                Some(TypedPattern::Binding(TypedBinder {
                    var: name.clone(),
                    typ: binding_type.clone(),
                }))
            }
            ParsedPattern::Wildcard { range } => {
                errors.push(TypeError::new(
                    TypeErrorKind::LetBindsNothing,
                    range.clone(),
                ));
                None
            }
            pattern => {
                if let Some(refutable) = refutable_part(pattern) {
                    errors.push(TypeError::new(
                        TypeErrorKind::LetPatternRefutable,
                        refutable.range().clone(),
                    ));
                    None
                } else if let Type::Data(data) = &binding_type {
                    let typed = typecheck_pattern(
                        pattern,
                        data,
                        type_env,
                        registry,
                        &mut bindings,
                        definition_links,
                        errors,
                    );
                    if typed.is_some() && bindings.is_empty() {
                        errors.push(TypeError::new(
                            TypeErrorKind::LetBindsNothing,
                            pattern.range().clone(),
                        ));
                        None
                    } else {
                        typed
                    }
                } else {
                    errors.push(TypeError::new(
                        TypeErrorKind::PatternTypeMismatch {
                            expected: binding_type.clone(),
                        },
                        pattern.range().clone(),
                    ));
                    None
                }
            }
        };
        let Some(typed_pattern) = typed_pattern else {
            complete = false;
            break;
        };
        let mut pushed = Vec::new();
        for (name, typ, range) in bindings {
            let ok = var_env
                .push(name.clone(), typ.clone(), range.clone())
                .is_ok();
            if ok {
                annotations.push(HoverAnnotation::VarName {
                    range,
                    typ,
                    var_name: name,
                });
            } else {
                errors.push(TypeError::new(
                    TypeErrorKind::VariableAlreadyDefined { name },
                    range,
                ));
            }
            pushed.push(ok);
        }
        if let (Some(declared), Some(typed_value)) = (&declared_type, &typed_value) {
            let value_type = typed_value.typ();
            if value_type != *declared {
                errors.push(TypeError::new(
                    TypeErrorKind::TypeMismatch {
                        context: TypeMismatchContext::LetBinding,
                        expected: declared.clone(),
                        found: value_type,
                    },
                    binding.value_expr.range().clone(),
                ));
            }
        }
        checked.push(Checked::Let(typed_pattern, typed_value, pushed));
    }
    let typed_tail = if complete {
        typecheck_expr(
            &block.tail,
            expected_type,
            forwarded_params,
            var_env,
            type_env,
            registry,
            annotations,
            definition_links,
            asset_references,
            errors,
        )
    } else {
        None
    };
    let mut all_pushed = true;
    for entry in checked.iter().rev() {
        let pushed = match entry {
            Checked::Let(_, _, pushed) => pushed.as_slice(),
            Checked::Expr(_) => continue,
        };
        for pushed in pushed.iter().rev() {
            if *pushed {
                let (name, entry) = var_env.pop();
                if !entry.accessed {
                    errors.push(TypeError::new(
                        TypeErrorKind::UnusedVariable { var_name: name },
                        entry.range,
                    ));
                }
            } else {
                all_pushed = false;
            }
        }
    }
    if !all_pushed {
        return None;
    }
    let tail = typed_tail?;
    if checked.is_empty() {
        return Some(tail);
    }
    Some(TypedExpr::Block {
        statements: checked
            .into_iter()
            .map(|entry| {
                Some(match entry {
                    Checked::Let(pattern, typed_value, _) => TypedStatement::Let(TypedLetBinding {
                        pattern,
                        value: typed_value?,
                    }),
                    Checked::Expr(typed) => TypedStatement::Expr(typed?),
                })
            })
            .collect::<Option<_>>()?,
        tail: Box::new(tail),
    })
}

/// The first part of a let pattern that does not match every value: a
/// part other than a name, `_`, a tuple or a record.
fn refutable_part(pattern: &ParsedPattern) -> Option<&ParsedPattern> {
    match pattern {
        ParsedPattern::Wildcard { .. } | ParsedPattern::Binding { .. } => None,
        ParsedPattern::Tuple { args, .. } => args.iter().find_map(refutable_part),
        ParsedPattern::Record { fields, .. } => fields
            .iter()
            .find_map(|(_, _, field)| refutable_part(field)),
        ParsedPattern::BoolTrue { .. }
        | ParsedPattern::BoolFalse { .. }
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
    use crate::hop::parsing::parse_expr;
    use crate::hop::typing::test_module_builder::TestModuleBuilder;
    use crate::hop::typing::type_registry_builder::{Ty, TypeRegistryBuilder, test_module};
    use expect_test::{Expect, expect};
    use indoc::indoc;

    fn run_check(
        module: impl Into<TestModuleBuilder>,
        env_vars: &[(&str, Ty)],
        expr_str: &str,
    ) -> (String, bool) {
        let module = module.into().build();

        let type_env = module.type_env();

        let decl_range = DocumentCursor::new(test_module(), String::new()).eof_range();
        let mut env = module.scope();
        for (var_name, ty) in env_vars {
            let _ = env.push(
                VarName::parse(var_name).unwrap(),
                ty.clone().into(),
                decl_range.clone(),
            );
        }

        let mut asset_references = Vec::new();

        let mut iter = DocumentCursor::new(test_module(), expr_str.to_string());
        let mut comments = Vec::new();
        let mut errors = Vec::new();
        let expr =
            parse_expr(&mut iter, &mut comments, &mut errors).expect("Failed to parse expression");

        let mut annotations = Vec::new();
        let mut definition_links = Vec::new();

        let mut type_errors = Vec::new();
        match typecheck_expr(
            &expr,
            None,
            &[],
            &mut env,
            &type_env,
            module.registry(),
            &mut annotations,
            &mut definition_links,
            &mut asset_references,
            &mut type_errors,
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
        let (actual, ok) = run_check(module, env_vars, expr_str);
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
        let (actual, ok) = run_check(module, env_vars, expr_str);
        if ok {
            panic!("expected a type error, but expression typechecked to: {actual}");
        }
        expected.assert_eq(&actual);
    }

    #[test]
    fn reports_an_error_for_each_broken_operand() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "left + right",
            expect![[r#"
                error: Undefined variable: left
                left + right
                ^^^^

                error: Undefined variable: right
                left + right
                       ^^^^^
            "#]],
        );
    }

    #[test]
    fn reports_an_error_for_each_broken_argument() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "join!(count, count)",
            expect![[r#"
                error: Expected String got Int
                join!(count, count)
                      ^^^^^

                error: Expected String got Int
                join!(count, count)
                             ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_between_string_and_number() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String), ("count", Ty::Float)],
            "name == count",
            expect![[r#"
                error: Cannot compare String to Float
                name == count
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_between_bool_and_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("enabled", Ty::Bool), ("name", Ty::String)],
            "enabled == name",
            expect![[r#"
                error: Cannot compare Bool to String
                enabled == name
                ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_undefined_variable() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "undefined_var",
            expect![[r#"
                error: Undefined variable: undefined_var
                undefined_var
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_field_access_on_undefined_variable() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "notdefined.foo.bar",
            expect![[r#"
                error: Undefined variable: notdefined
                notdefined.foo.bar
                ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_negation_of_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "!name",
            expect![[r#"
                error: Expected Bool got String
                !name
                 ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_negation_of_number() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Float)],
            "!count",
            expect![[r#"
                error: Expected Bool got Float
                !count
                 ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_numeric_negation_of_int() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int)],
            "-x",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_numeric_negation_of_float() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Float)],
            "-x",
            expect!["Float"],
        );
    }

    #[test]
    fn accepts_numeric_negation_of_int_literal() {
        accept(TypeRegistryBuilder::new(), &[], "-42", expect!["Int"]);
    }

    #[test]
    fn accepts_numeric_negation_of_float_literal() {
        accept(TypeRegistryBuilder::new(), &[], "-3.14", expect!["Float"]);
    }

    #[test]
    fn rejects_numeric_negation_of_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "-name",
            expect![[r#"
                error: Expected Int or Float got String
                -name
                 ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_numeric_negation_of_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool)],
            "-flag",
            expect![[r#"
                error: Expected Int or Float got Bool
                -flag
                 ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_basic_variable_lookup() {
        accept(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_string_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#""hello world""#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_bool_literal_true() {
        accept(TypeRegistryBuilder::new(), &[], "true", expect!["Bool"]);
    }

    #[test]
    fn accepts_bool_literal_false() {
        accept(TypeRegistryBuilder::new(), &[], "false", expect!["Bool"]);
    }

    #[test]
    fn accepts_int_literal() {
        accept(TypeRegistryBuilder::new(), &[], "42", expect!["Int"]);
    }

    #[test]
    fn accepts_float_literal() {
        accept(TypeRegistryBuilder::new(), &[], "3.14", expect!["Float"]);
    }

    #[test]
    fn accepts_string_equality() {
        accept(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            r#"name == "alice""#,
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_equality_between_float_and_int() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Float)],
            "count == 42",
            expect![[r#"
                error: Type Float can not be compared for equality
                count == 42
                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_float_equality() {
        reject(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Float), ("b", Ty::Float)],
            "a == b",
            expect![[r#"
                error: Type Float can not be compared for equality
                a == b
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_of_an_array_of_floats() {
        reject(
            TypeRegistryBuilder::new(),
            &[("a", Ty::array(Ty::Float)), ("b", Ty::array(Ty::Float))],
            "a == b",
            expect![[r#"
                error: Type Array[Float] can not be compared for equality, as it holds a Float
                a == b
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_of_a_record_with_a_float_field() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("name", Ty::String), ("price", Ty::Float)]),
            &[("a", Ty::named("Item")), ("b", Ty::named("Item"))],
            "a != b",
            expect![[r#"
                error: Type Item can not be compared for equality, as Item.price holds a Float
                a != b
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_of_a_record_with_a_function_field() {
        reject(
            TypeRegistryBuilder::new().record("Item", [("label", Ty::function([], Ty::String))]),
            &[("a", Ty::named("Item")), ("b", Ty::named("Item"))],
            "a == b",
            expect![[r#"
                error: Type Item can not be compared for equality, as Item.label holds a function
                a == b
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_of_records_that_nest_an_enum_with_a_float() {
        reject(
            TypeRegistryBuilder::new()
                .enum_(
                    "Shape",
                    [("Circle", vec![("radius", Ty::Float)]), ("Empty", vec![])],
                )
                .record("Column", [("shapes", Ty::array(Ty::named("Shape")))]),
            &[
                ("a", Ty::option(Ty::named("Column"))),
                ("b", Ty::option(Ty::named("Column"))),
            ],
            "a == b",
            expect![[r#"
                error: Type Option[Column] can not be compared for equality, as Shape.radius holds a Float
                a == b
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_function_equality() {
        reject(
            TypeRegistryBuilder::new(),
            &[("f", Ty::function([], Ty::Int))],
            "f == f",
            expect![[r#"
                error: Type Fn[Int] can not be compared for equality
                f == f
                ^
            "#]],
        );
    }

    #[test]
    fn accepts_equality_of_arrays_of_records() {
        accept(
            TypeRegistryBuilder::new().record("Item", [("name", Ty::String), ("count", Ty::Int)]),
            &[
                ("a", Ty::array(Ty::named("Item"))),
                ("b", Ty::array(Ty::named("Item"))),
            ],
            "a == b",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_equality_of_tuples() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::tuple([Ty::Int, Ty::String]))],
            "a == (1, \"A\")",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_array_compared_to_empty_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::array(Ty::Int))],
            "a == []",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_equality_of_a_recursive_enum() {
        accept(
            TypeRegistryBuilder::new().enum_(
                "Chain",
                [
                    (
                        "Cons",
                        vec![("head", Ty::Int), ("tail", Ty::named("Chain"))],
                    ),
                    ("Nil", vec![]),
                ],
            ),
            &[("a", Ty::named("Chain")), ("b", Ty::named("Chain"))],
            "a == b",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_bool_equality() {
        accept(
            TypeRegistryBuilder::new(),
            &[("enabled", Ty::Bool)],
            "enabled == true",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_chained_equality() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Bool), ("b", Ty::Bool)],
            "a == b == true",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_negation_of_variable() {
        accept(
            TypeRegistryBuilder::new(),
            &[("enabled", Ty::Bool)],
            "!enabled",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_negation_of_true() {
        accept(TypeRegistryBuilder::new(), &[], "!true", expect!["Bool"]);
    }

    #[test]
    fn accepts_negation_of_false() {
        accept(TypeRegistryBuilder::new(), &[], "!false", expect!["Bool"]);
    }

    #[test]
    fn accepts_greater_than_with_ints() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Int)],
            "x > y",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_greater_than_with_floats() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Float), ("y", Ty::Float)],
            "x > y",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_greater_than_with_mixed_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Float)],
            "x > y",
            expect![[r#"
                error: Cannot compare Int to Float
                x > y
                ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_less_than_or_equal_with_ints() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Int)],
            "x <= y",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_less_than_or_equal_with_floats() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Float), ("y", Ty::Float)],
            "x <= y",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_less_than_or_equal_with_mixed_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Float)],
            "x <= y",
            expect![[r#"
                error: Cannot compare Int to Float
                x <= y
                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_greater_than_or_equal_with_ints() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Int)],
            "x >= y",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_greater_than_or_equal_with_floats() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Float), ("y", Ty::Float)],
            "x >= y",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_greater_than_or_equal_with_mixed_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Float)],
            "x >= y",
            expect![[r#"
                error: Cannot compare Int to Float
                x >= y
                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_negation_with_equality() {
        accept(
            TypeRegistryBuilder::new().record("User", [("active", Ty::Bool)]),
            &[("user", Ty::named("User"))],
            "!user.active == false",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_parenthesized_negation() {
        accept(
            TypeRegistryBuilder::new()
                .record("Status", [("enabled", Ty::Bool)])
                .record("Config", [("active", Ty::Bool)]),
            &[
                ("status", Ty::named("Status")),
                ("config", Ty::named("Config")),
            ],
            "!(status.enabled == config.active)",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_string_concatenation() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#""hello" + "world""#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_multiple_string_concatenation() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#""hello" + " " + "world""#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_string_concatenation_with_variables() {
        accept(
            TypeRegistryBuilder::new(),
            &[("greeting", Ty::String), ("name", Ty::String)],
            r#"greeting + " " + name"#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_concatenation_with_left_number() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"42 + "hello""#,
            expect![[r#"
                error: Cannot add values of incompatible types: Int + String
                42 + "hello"
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_concatenation_with_right_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#""hello" + true"#,
            expect![[r#"
                error: Cannot add values of incompatible types: String + Bool
                "hello" + true
                ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_int_addition() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"42 + 58"#,
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_string_concatenation_with_field_access() {
        accept(
            TypeRegistryBuilder::new().record(
                "User",
                [("first_name", Ty::String), ("last_name", Ty::String)],
            ),
            &[("user", Ty::named("User"))],
            r#"user.first_name + " " + user.last_name"#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_concatenation_result_comparison() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#""a" + "b" == "ab""#,
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_and_with_bool_variables() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Bool), ("b", Ty::Bool)],
            "a && b",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_and_with_bool_literals() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "true && false",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_and_with_field_access() {
        accept(
            TypeRegistryBuilder::new()
                .record("User", [("enabled", Ty::Bool), ("active", Ty::Bool)]),
            &[("user", Ty::named("User"))],
            "user.enabled && user.active",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_and_with_comparison() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Int), ("enabled", Ty::Bool)],
            "x > y && enabled",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_logical_and_with_left_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String), ("enabled", Ty::Bool)],
            "name && enabled",
            expect![[r#"
                error: Expected Bool got String
                name && enabled
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_logical_and_with_right_int() {
        reject(
            TypeRegistryBuilder::new(),
            &[("enabled", Ty::Bool), ("count", Ty::Int)],
            "enabled && count",
            expect![[r#"
                error: Expected Bool got Int
                enabled && count
                           ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_logical_and_with_both_strings() {
        reject(
            TypeRegistryBuilder::new(),
            &[("a", Ty::String), ("b", Ty::String)],
            "a && b",
            expect![[r#"
                error: Expected Bool got String
                a && b
                ^
            "#]],
        );
    }

    #[test]
    fn accepts_and_handle_logical_and_precedence() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Bool), ("b", Ty::Bool), ("c", Ty::Bool)],
            "a && b == c",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_or_with_bool_variables() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Bool), ("b", Ty::Bool)],
            "a || b",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_or_with_bool_literals() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "true || false",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_or_with_field_access() {
        accept(
            TypeRegistryBuilder::new()
                .record("User", [("enabled", Ty::Bool), ("active", Ty::Bool)]),
            &[("user", Ty::named("User"))],
            "user.enabled || user.active",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_logical_or_with_comparison() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Int), ("enabled", Ty::Bool)],
            "x > y || enabled",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_logical_or_with_left_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String), ("enabled", Ty::Bool)],
            "name || enabled",
            expect![[r#"
                error: Expected Bool got String
                name || enabled
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_logical_or_with_right_int() {
        reject(
            TypeRegistryBuilder::new(),
            &[("enabled", Ty::Bool), ("count", Ty::Int)],
            "enabled || count",
            expect![[r#"
                error: Expected Bool got Int
                enabled || count
                           ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_logical_or_with_both_strings() {
        reject(
            TypeRegistryBuilder::new(),
            &[("a", Ty::String), ("b", Ty::String)],
            "a || b",
            expect![[r#"
                error: Expected Bool got String
                a || b
                ^
            "#]],
        );
    }

    #[test]
    fn accepts_and_handle_logical_or_precedence() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Bool), ("b", Ty::Bool), ("c", Ty::Bool)],
            "a || b == c",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_mixed_logical_operators() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Bool), ("b", Ty::Bool), ("c", Ty::Bool)],
            "a && b || c",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_and_handle_complex_logical_operator_precedence() {
        accept(
            TypeRegistryBuilder::new(),
            &[
                ("a", Ty::Bool),
                ("b", Ty::Bool),
                ("c", Ty::Bool),
                ("d", Ty::Bool),
            ],
            "a || b && c || d",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_int_addition_with_variables() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Int)],
            "x + y",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_float_addition_with_variables() {
        accept(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Float), ("y", Ty::Float)],
            "x + y",
            expect!["Float"],
        );
    }

    #[test]
    fn accepts_string_addition_with_variables() {
        accept(
            TypeRegistryBuilder::new(),
            &[("s1", Ty::String), ("s2", Ty::String)],
            "s1 + s2",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_int_literal_addition() {
        accept(TypeRegistryBuilder::new(), &[], "42 + 17", expect!["Int"]);
    }

    #[test]
    fn accepts_float_literal_addition() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "3.14 + 2.71",
            expect!["Float"],
        );
    }

    #[test]
    fn accepts_string_literal_concatenation() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#""hello" + " world""#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_addition_of_int_and_float() {
        reject(
            TypeRegistryBuilder::new(),
            &[("x", Ty::Int), ("y", Ty::Float)],
            "x + y",
            expect![[r#"
                error: Cannot add values of incompatible types: Int + Float
                x + y
                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_addition_of_string_and_int() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String), ("count", Ty::Int)],
            "name + count",
            expect![[r#"
                error: Cannot add values of incompatible types: String + Int
                name + count
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_addition_of_bool_and_int() {
        reject(
            TypeRegistryBuilder::new(),
            &[("flag", Ty::Bool), ("count", Ty::Int)],
            "flag + count",
            expect![[r#"
                error: Cannot add values of incompatible types: Bool + Int
                flag + count
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_mixed_addition_and_comparison() {
        accept(
            TypeRegistryBuilder::new(),
            &[("a", Ty::Int), ("b", Ty::Int), ("c", Ty::Int)],
            "a + b > c",
            expect!["Bool"],
        );
    }

    ///////////////////////////////////////////////////////////////////////////
    // ARRAYS                                                                //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn rejects_array_with_different_element_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "[1, true]",
            expect![[r#"
                error: Expected Int got Bool
                [1, true]
                    ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_array_with_trailing_comma() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "[\n\t1,\n\t2,\n\t3,\n]",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn accepts_single_element_array_with_trailing_comma() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            indoc! {r#"
            [
            	"hello",
            ]
        "#},
            expect!["Array[String]"],
        );
    }

    #[test]
    fn rejects_field_access_on_nested_array() {
        reject(
            TypeRegistryBuilder::new()
                .record("Profile", [("name", Ty::String), ("active", Ty::Bool)])
                .record("UserInfo", [("profile", Ty::named("Profile"))])
                .record("Config", [("users", Ty::array(Ty::named("UserInfo")))]),
            &[("config", Ty::named("Config"))],
            "config.users.profile.name",
            expect![[r#"
                error: Array[UserInfo] can not be used as a record
                config.users.profile.name
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_field_access_on_array() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[("users", Ty::array(Ty::named("User")))],
            "users.name",
            expect![[r#"
                error: Array[User] can not be used as a record
                users.name
                ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_array_of_some_and_none() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "[Some(1), Some(2), None]",
            expect!["Array[Option[Int]]"],
        );
    }

    #[test]
    fn accepts_array_of_arrays_with_empty_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "[[1,2],[2,3],[]]",
            expect!["Array[Array[Int]]"],
        );
    }

    #[test]
    fn rejects_array_with_mismatched_option_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"[Some(1), Some("1")]"#,
            expect![[r#"
                error: Expected Option[Int] got Option[String]
                [Some(1), Some("1")]
                          ^^^^^^^^^
            "#]],
        );
    }

    ///////////////////////////////////////////////////////////////////////////
    // RECORDS                                                               //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn accepts_simple_record_expression() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[],
            r#"User {name: "John", age: 30}"#,
            expect!["User"],
        );
    }

    #[test]
    fn accepts_record_expression_with_variables() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user_name", Ty::String), ("user_age", Ty::Int)],
            "User {name: user_name, age: user_age}",
            expect!["User"],
        );
    }

    #[test]
    fn rejects_literal_of_undefined_record() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"User {name: "John"}"#,
            expect![[r#"
                error: Type 'User' is not defined
                User {name: "John"}
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_naming_an_enum() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green"]),
            &[],
            r#"Color {name: "John"}"#,
            expect![[r#"
                error: Type 'Color' is not defined
                Color {name: "John"}
                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_field_access() {
        reject(
            TypeRegistryBuilder::new().record("Data", [("field", Ty::String)]),
            &[("data", Ty::named("Data"))],
            "data.unknown",
            expect![[r#"
                error: Field 'unknown' not found in record 'Data'
                data.unknown
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_equality_of_same_field_types() {
        accept(
            TypeRegistryBuilder::new()
                .record("User", [("name", Ty::String)])
                .record("Admin", [("name", Ty::String)]),
            &[("user", Ty::named("User")), ("admin", Ty::named("Admin"))],
            "user.name == admin.name",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_field_access_on_non_record() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Float)],
            "count.value",
            expect![[r#"
                error: Float can not be used as a record
                count.value
                ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_deep_field_access() {
        accept(
            TypeRegistryBuilder::new()
                .record("Connection", [("host", Ty::String)])
                .record("Database", [("connection", Ty::named("Connection"))])
                .record("Config", [("database", Ty::named("Database"))])
                .record("System", [("config", Ty::named("Config"))]),
            &[("system", Ty::named("System"))],
            "system.config.database.connection.host",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_multiple_field_accesses() {
        accept(
            TypeRegistryBuilder::new().record("Obj", [("name", Ty::String), ("title", Ty::String)]),
            &[("obj", Ty::named("Obj"))],
            "obj.name == obj.title",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_record_expression_with_missing_field() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[],
            r#"User {name: "John"}"#,
            expect![[r#"
                error: Record 'User' is missing fields: age
                User {name: "John"}
                ^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn lists_missing_record_fields_in_declaration_order() {
        reject(
            TypeRegistryBuilder::new().record(
                "User",
                [
                    ("zip", Ty::Int),
                    ("name", Ty::String),
                    ("age", Ty::Int),
                    ("email", Ty::String),
                ],
            ),
            &[],
            r#"User {age: 1}"#,
            expect![[r#"
                error: Record 'User' is missing fields: zip, name, email
                User {age: 1}
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_field_access() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[("user", Ty::named("User"))],
            "user.name",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_nested_field_access() {
        accept(
            TypeRegistryBuilder::new()
                .record("Profile", [("name", Ty::String)])
                .record("User", [("profile", Ty::named("Profile"))])
                .record("App", [("user", Ty::named("User"))]),
            &[("app", Ty::named("App"))],
            "app.user.profile.name",
            expect!["String"],
        );
    }

    #[test]
    fn rejects_record_expression_with_unknown_field() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[],
            r#"User {name: "John", email: "john@example.com"}"#,
            expect![[r#"
                error: Unknown field 'email' in record 'User'
                User {name: "John", email: "john@example.com"}
                                    ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_type_mismatch() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[],
            r#"User {name: "John", age: "thirty"}"#,
            expect![[r#"
                error: Expected Int got String
                User {name: "John", age: "thirty"}
                                         ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_nested_record_expression() {
        accept(
            TypeRegistryBuilder::new()
                .record("Address", [("city", Ty::String)])
                .record(
                    "User",
                    [("name", Ty::String), ("address", Ty::named("Address"))],
                ),
            &[],
            r#"User {name: "John", address: Address {city: "NYC"}}"#,
            expect!["User"],
        );
    }

    #[test]
    fn accepts_record_with_array_field() {
        accept(
            TypeRegistryBuilder::new().record("Data", [("items", Ty::array(Ty::String))]),
            &[("data", Ty::named("Data"))],
            "data.items",
            expect!["Array[String]"],
        );
    }

    #[test]
    fn rejects_record_expression_with_duplicate_field() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[],
            r#"User {name: "John", name: "Jane"}"#,
            expect![[r#"
                error: Duplicate field 'name' in record 'User'
                User {name: "John", name: "Jane"}
                                    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_duplicate_field_of_wrong_type() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[],
            r#"User {name: "John", name: 42}"#,
            expect![[r#"
                error: Duplicate field 'name' in record 'User'
                User {name: "John", name: 42}
                                    ^^^^
            "#]],
        );
    }

    ///////////////////////////////////////////////////////////////////////////
    // FUNCTIONAL RECORD UPDATE                                              //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn accepts_record_expression_with_spread_completing_missing_fields() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            r#"User {...user, name: "Jane"}"#,
            expect!["User"],
        );
    }

    #[test]
    fn accepts_record_expression_with_only_spread() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            "User {...user}",
            expect!["User"],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_of_field_access() {
        accept(
            TypeRegistryBuilder::new()
                .record("State", [("query", Ty::String), ("num", Ty::Int)])
                .record("App", [("state", Ty::named("State"))]),
            &[("app", Ty::named("App"))],
            "State {...app.state, num: 1}",
            expect!["State"],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_and_all_fields_overridden() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            r#"User {...user, name: "Jane", age: 30}"#,
            expect!["User"],
        );
    }

    #[test]
    fn rejects_record_expression_with_spread_of_different_record_type() {
        reject(
            TypeRegistryBuilder::new()
                .record("User", [("name", Ty::String)])
                .record("Admin", [("name", Ty::String)]),
            &[("admin", Ty::named("Admin"))],
            r#"User {...admin, name: "Jane"}"#,
            expect![[r#"
                error: Expected User got Admin
                User {...admin, name: "Jane"}
                         ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_spread_of_non_record_type() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[("name", Ty::String)],
            "User {...name}",
            expect![[r#"
                error: Expected User got String
                User {...name}
                         ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_spread_and_unknown_field() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[("user", Ty::named("User"))],
            r#"User {...user, email: "john@example.com"}"#,
            expect![[r#"
                error: Unknown field 'email' in record 'User'
                User {...user, email: "john@example.com"}
                               ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_spread_and_duplicate_field() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            r#"User {...user, name: "John", name: "Jane"}"#,
            expect![[r#"
                error: Duplicate field 'name' in record 'User'
                User {...user, name: "John", name: "Jane"}
                                             ^^^^
            "#]],
        );
    }

    ///////////////////////////////////////////////////////////////////////////
    // ENUMS                                                                 //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn accepts_enum_equality() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("a", Ty::named("Color")), ("b", Ty::named("Color"))],
            "a == b",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_enum_inequality() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("a", Ty::named("Color")), ("b", Ty::named("Color"))],
            "a != b",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_equality_between_different_enum_types() {
        reject(
            TypeRegistryBuilder::new()
                .enum_unit("Color", ["Red", "Green", "Blue"])
                .enum_unit("Size", ["Small", "Medium", "Large"]),
            &[("color", Ty::named("Color")), ("size", Ty::named("Size"))],
            "color == size",
            expect![[r#"
                error: Cannot compare Color to Size
                color == size
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_inequality_between_different_enum_types() {
        reject(
            TypeRegistryBuilder::new()
                .enum_unit("Color", ["Red", "Green", "Blue"])
                .enum_unit("Size", ["Small", "Medium", "Large"]),
            &[("color", Ty::named("Color")), ("size", Ty::named("Size"))],
            "color != size",
            expect![[r#"
                error: Cannot compare Color to Size
                color != size
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_between_enum_and_string() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color")), ("name", Ty::String)],
            "color == name",
            expect![[r#"
                error: Cannot compare Color to String
                color == name
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_between_enum_and_int() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color")), ("count", Ty::Int)],
            "color == count",
            expect![[r#"
                error: Cannot compare Color to Int
                color == count
                ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_equality_between_enum_and_bool() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color")), ("flag", Ty::Bool)],
            "color == flag",
            expect![[r#"
                error: Cannot compare Color to Bool
                color == flag
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_less_than_comparison_on_enums() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("a", Ty::named("Color")), ("b", Ty::named("Color"))],
            "a < b",
            expect![[r#"
                error: Type Color is not comparable
                a < b
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_greater_than_comparison_on_enums() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("a", Ty::named("Color")), ("b", Ty::named("Color"))],
            "a > b",
            expect![[r#"
                error: Type Color is not comparable
                a > b
                ^
            "#]],
        );
    }

    #[test]
    fn accepts_enum_in_record_field_equality() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive", "Pending"])
                .record(
                    "Item",
                    [("name", Ty::String), ("status", Ty::named("Status"))],
                ),
            &[("item", Ty::named("Item")), ("status", Ty::named("Status"))],
            "item.status == status",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_enum_equality_with_field_access() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive"])
                .record("Item", [("status", Ty::named("Status"))])
                .record("Column", [("status", Ty::named("Status"))]),
            &[("item", Ty::named("Item")), ("column", Ty::named("Column"))],
            "item.status == column.status",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_enum_expression() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[],
            "Color::Red",
            expect!["Color"],
        );
    }

    #[test]
    fn rejects_undefined_enum_variant() {
        reject(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[],
            "Color::Yellow",
            expect![[r#"
                error: Variant 'Yellow' is not defined in enum 'Color'
                Color::Yellow
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_undefined_enum() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "Missing::Red",
            expect![[r#"
                error: Type 'Missing' is not defined
                Missing::Red
                ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_expression_naming_a_record() {
        reject(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[],
            "User::Admin",
            expect![[r#"
                error: Type 'User' is not defined
                User::Admin
                ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_enum_variant_with_fields() {
        accept(
            TypeRegistryBuilder::new().enum_(
                "Outcome",
                [
                    ("Success", vec![("value", Ty::Int)]),
                    ("Failure", vec![("message", Ty::String)]),
                ],
            ),
            &[],
            "Outcome::Success {value: 42}",
            expect!["Outcome"],
        );
    }

    #[test]
    fn accepts_enum_variant_with_multiple_fields() {
        accept(
            TypeRegistryBuilder::new().enum_(
                "Point",
                [
                    ("XY", vec![("x", Ty::Int), ("y", Ty::Int)]),
                    ("Origin", vec![]),
                ],
            ),
            &[],
            "Point::XY {x: 10, y: 20}",
            expect!["Point"],
        );
    }

    #[test]
    fn rejects_enum_variant_with_duplicate_field() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Point",
                [
                    ("XY", vec![("x", Ty::Int), ("y", Ty::Int)]),
                    ("Origin", vec![]),
                ],
            ),
            &[],
            "Point::XY {x: 1, x: 2, y: 3}",
            expect![[r#"
                error: Duplicate field 'x' in enum variant 'Point::XY'
                Point::XY {x: 1, x: 2, y: 3}
                                 ^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_missing_field() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Outcome",
                [
                    ("Success", vec![("value", Ty::Int)]),
                    ("Failure", vec![("message", Ty::String)]),
                ],
            ),
            &[],
            "Outcome::Success {}",
            expect![[r#"
                error: Enum variant 'Outcome::Success' is missing fields: value
                Outcome::Success {}
                ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_missing_two_fields() {
        reject(
            TypeRegistryBuilder::new()
                .enum_("Point", [("XY", vec![("x", Ty::Int), ("y", Ty::Int)])]),
            &[],
            "Point::XY {}",
            expect![[r#"
                error: Enum variant 'Point::XY' is missing fields: x, y
                Point::XY {}
                ^^^^^^^^^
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
            &[],
            "Outcome::Success {wrong: 42}",
            expect![[r#"
                error: Unknown field 'wrong' in enum variant 'Outcome::Success'
                Outcome::Success {wrong: 42}
                                  ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_field_type_mismatch() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Outcome",
                [
                    ("Success", vec![("value", Ty::Int)]),
                    ("Failure", vec![("message", Ty::String)]),
                ],
            ),
            &[],
            r#"Outcome::Success {value: "hello"}"#,
            expect![[r#"
                error: Expected Int got String
                Outcome::Success {value: "hello"}
                                         ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_fields_on_unit_variant() {
        reject(
            TypeRegistryBuilder::new().enum_(
                "Maybe",
                [("Just", vec![("value", Ty::Int)]), ("Nothing", vec![])],
            ),
            &[],
            "Maybe::Nothing {value: 42}",
            expect![[r#"
                error: Unknown field 'value' in enum variant 'Maybe::Nothing'
                Maybe::Nothing {value: 42}
                                ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_enum_variant_in_equality() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[("color", Ty::named("Color"))],
            "Color::Red == color",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_enum_variant_in_record_field_assignment() {
        accept(
            TypeRegistryBuilder::new()
                .enum_unit("Status", ["Active", "Inactive"])
                .record(
                    "User",
                    [("name", Ty::String), ("status", Ty::named("Status"))],
                ),
            &[],
            r#"User {name: "Alice", status: Status::Active}"#,
            expect!["User"],
        );
    }

    #[test]
    fn accepts_two_enum_variants_in_equality() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[],
            "Color::Red == Color::Green",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_equality_between_different_enums_with_same_variants() {
        reject(
            TypeRegistryBuilder::new()
                .enum_unit("Color", ["Red", "Green", "Blue"])
                .enum_unit("Shade", ["Red", "Green", "Blue"]),
            &[],
            "Color::Red == Shade::Red",
            expect![[r#"
                error: Cannot compare Color to Shade
                Color::Red == Shade::Red
                ^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    ///////////////////////////////////////////////////////////////////////////
    // OPTION TYPE                                                           //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn accepts_some_with_integer_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(42)",
            expect!["Option[Int]"],
        );
    }

    #[test]
    fn accepts_some_with_string_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"Some("hello")"#,
            expect!["Option[String]"],
        );
    }

    #[test]
    fn accepts_some_with_bool_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(true)",
            expect!["Option[Bool]"],
        );
    }

    #[test]
    fn accepts_some_with_float_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(3.14)",
            expect!["Option[Float]"],
        );
    }

    #[test]
    fn accepts_some_with_variable() {
        accept(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "Some(name)",
            expect!["Option[String]"],
        );
    }

    #[test]
    fn accepts_some_with_field_access() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String)]),
            &[("user", Ty::named("User"))],
            "Some(user.name)",
            expect!["Option[String]"],
        );
    }

    #[test]
    fn accepts_nested_some() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(Some(42))",
            expect!["Option[Option[Int]]"],
        );
    }

    #[test]
    fn accepts_some_with_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some([1, 2, 3])",
            expect!["Option[Array[Int]]"],
        );
    }

    #[test]
    fn accepts_some_with_record_expression() {
        accept(
            TypeRegistryBuilder::new().record("Point", [("x", Ty::Int), ("y", Ty::Int)]),
            &[],
            "Some(Point{x: 1, y: 2})",
            expect!["Option[Point]"],
        );
    }

    #[test]
    fn accepts_some_with_enum_expression() {
        accept(
            TypeRegistryBuilder::new().enum_unit("Color", ["Red", "Green", "Blue"]),
            &[],
            "Some(Color::Red)",
            expect!["Option[Color]"],
        );
    }

    #[test]
    fn accepts_option_variable() {
        accept(
            TypeRegistryBuilder::new(),
            &[("maybe_count", Ty::option(Ty::Int))],
            "maybe_count",
            expect!["Option[Int]"],
        );
    }

    #[test]
    fn accepts_option_in_record_field() {
        accept(
            TypeRegistryBuilder::new()
                .record("User", [("name", Ty::String), ("age", Ty::option(Ty::Int))]),
            &[("user", Ty::named("User"))],
            "user.age",
            expect!["Option[Int]"],
        );
    }

    #[test]
    fn accepts_none_in_record_field_assignment() {
        accept(
            TypeRegistryBuilder::new().record(
                "User",
                [("name", Ty::String), ("nickname", Ty::option(Ty::String))],
            ),
            &[],
            r#"User {name: "Alice", nickname: None}"#,
            expect!["User"],
        );
    }

    #[test]
    fn accepts_some_in_record_field_assignment() {
        accept(
            TypeRegistryBuilder::new().record(
                "User",
                [("name", Ty::String), ("nickname", Ty::option(Ty::String))],
            ),
            &[],
            r#"User {name: "Alice", nickname: Some("Ali")}"#,
            expect!["User"],
        );
    }

    #[test]
    fn accepts_nested_option_in_record_field() {
        accept(
            TypeRegistryBuilder::new()
                .record("Config", [("value", Ty::option(Ty::option(Ty::Int)))]),
            &[],
            "Config {value: Some(Some(42))}",
            expect!["Config"],
        );
    }

    #[test]
    fn accepts_none_for_nested_option_field() {
        accept(
            TypeRegistryBuilder::new()
                .record("Config", [("value", Ty::option(Ty::option(Ty::Int)))]),
            &[],
            "Config {value: None}",
            expect!["Config"],
        );
    }

    #[test]
    fn accepts_array_of_options() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::option(Ty::Int)))],
            "items",
            expect!["Array[Option[Int]]"],
        );
    }

    #[test]
    fn accepts_option_of_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("maybe_items", Ty::option(Ty::array(Ty::Int)))],
            "maybe_items",
            expect!["Option[Array[Int]]"],
        );
    }

    #[test]
    fn rejects_none_without_context() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "None",
            expect![[r#"
                error: Cannot infer type of None
                None
                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_type_mismatch_in_option_field() {
        reject(
            TypeRegistryBuilder::new()
                .record("User", [("name", Ty::String), ("age", Ty::option(Ty::Int))]),
            &[],
            r#"User {name: "Alice", age: Some("thirty")}"#,
            expect![[r#"
                error: Expected Option[Int] got Option[String]
                User {name: "Alice", age: Some("thirty")}
                                          ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_non_option_for_option_field() {
        reject(
            TypeRegistryBuilder::new()
                .record("User", [("name", Ty::String), ("age", Ty::option(Ty::Int))]),
            &[],
            r#"User {name: "Alice", age: 30}"#,
            expect![[r#"
                error: Expected Option[Int] got Int
                User {name: "Alice", age: 30}
                                          ^^
            "#]],
        );
    }

    #[test]
    fn accepts_option_equality() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(1) == Some(2)",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_option_of_array_equality() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some([1]) == Some([1])",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_some_equals_none() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(1) == None",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_none_equals_some() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "None == Some(1)",
            expect![[r#"
                error: Cannot infer type of None
                None == Some(1)
                ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_nested_some_equals_some_none() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(Some(1)) == Some(None)",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_nested_some_equals_none() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "Some(Some(1)) == None",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_nested_some_with_different_inner_types() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"Some(Some(1)) == Some(Some("2"))"#,
            expect![[r#"
                error: Cannot compare Option[Option[Int]] to Option[Option[String]]
                Some(Some(1)) == Some(Some("2"))
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    ///////////////////////////////////////////////////////////////////////////
    // MATCH EXPRESSION - EMPTY                                              //
    ///////////////////////////////////////////////////////////////////////////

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

    ///////////////////////////////////////////////////////////////////////////
    // MATCH EXPRESSION - ENUM                                               //
    ///////////////////////////////////////////////////////////////////////////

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
            &[("name", Ty::String)],
            indoc! {r#"
                match name {
                    Color::Red => "red",
                }
            "#},
            expect![[r#"
                error: Match is not implemented for type String
                match name {
                      ^^^^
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
                    Status::Active => user.name + user.name,
                    Status::Inactive => user.name + user.name,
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

    ///////////////////////////////////////////////////////////////////////////
    // MATCH EXPRESSION - BOOLEAN                                            //
    ///////////////////////////////////////////////////////////////////////////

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

    ///////////////////////////////////////////////////////////////////////////
    // MATCH EXPRESSION - OPTION                                             //
    ///////////////////////////////////////////////////////////////////////////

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

    ///////////////////////////////////////////////////////////////////////////
    // MATCH EXPRESSION - BINDING PATTERN                                    //
    ///////////////////////////////////////////////////////////////////////////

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

    ///////////////////////////////////////////////////////////////////////////
    // MATCH EXPRESSION - RECORD                                             //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn accepts_record_match_with_all_fields() {
        accept(
            TypeRegistryBuilder::new().record("User", [("name", Ty::String), ("age", Ty::Int)]),
            &[("user", Ty::named("User"))],
            indoc! {r#"
                match user {
                    User{name: n, age: _} => n,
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
                    User{name: _, age: _} => "matched",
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
                    User{role: Role{title: _, salary: _}, created_at: _} => "matched",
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
                    User{role: Role{title: _, salary: _}, created_at: _} => 0,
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
                    User{name: n, status: Status::Active}   => n,
                    User{name: _, status: Status::Inactive} => "inactive",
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
                    User{name: n} => n,
                }
            "#},
            expect![[r#"
                error: Record 'User' is missing fields: age
                    User{name: n} => n,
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
                    User{name: n, email: e} => n,
                }
            "#},
            expect![[r#"
                error: Unknown field 'email' in record 'User'
                    User{name: n, email: e} => n,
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
                    Admin{name: n} => n,
                }
            "#},
            expect![[r#"
                error: Pattern does not match type User
                    Admin{name: n} => n,
                    ^^^^^^^^^^^^^^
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
                    User{name: n, age: a} => "hello",
                }
            "#},
            expect![[r#"
                warning: Unused variable n
                    User{name: n, age: a} => "hello",
                               ^

                warning: Unused variable a
                    User{name: n, age: a} => "hello",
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
                    User{name: _, email: Some(e)} => e,
                    User{name: n, email: None}    => n,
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
                    Some(User{name: n, age: _}) => n,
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

    ///////////////////////////////////////////////////////////////////////////
    // MACROS                                                                //
    ///////////////////////////////////////////////////////////////////////////

    #[test]
    fn accepts_join_macro_with_string_args() {
        accept(
            TypeRegistryBuilder::new(),
            &[("first", Ty::String), ("last", Ty::String)],
            "join!(first, last)",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_join_macro_with_no_args() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "join!()",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_join_macro_with_string_literals() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"join!("hello", "world")"#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_join_macro_with_non_string_arg() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "join!(count)",
            expect![[r#"
                error: Expected String got Int
                join!(count)
                      ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_format_macro_with_string_and_int_args() {
        accept(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String), ("count", Ty::Int)],
            r#"format!("a: {}, b: {}", name, count)"#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_format_macro_without_placeholders() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"format!("hello")"#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_format_macro_with_non_literal_format_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("template", Ty::String)],
            "format!(template)",
            expect![[r#"
                error: format! requires a string literal as its first argument
                format!(template)
                        ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_format_macro_with_no_args() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "format!()",
            expect![[r#"
                error: format! requires a string literal as its first argument
                format!()
                ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_format_macro_with_too_few_args() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            r#"format!("{} {}", name)"#,
            expect![[r#"
                error: format! expects 2 argument(s) for the format string, got 1
                format!("{} {}", name)
                ^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_format_macro_with_too_many_args() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            r#"format!("hello", name)"#,
            expect![[r#"
                error: format! expects 0 argument(s) for the format string, got 1
                format!("hello", name)
                ^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_format_macro_with_unsupported_arg_type() {
        reject(
            TypeRegistryBuilder::new(),
            &[("enabled", Ty::Bool)],
            r#"format!("{}", enabled)"#,
            expect![[r#"
                error: format! arguments must be String or Int, got Bool
                format!("{}", enabled)
                              ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_format_macro_with_escaped_braces() {
        accept(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            r#"format!("{{{}}}", name)"#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_format_macro_with_unmatched_brace() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            r#"format!("{ {}", name)"#,
            expect![[r#"
                error: format! only supports '{}' placeholders
                format!("{ {}", name)
                        ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_format_macro_with_invalid_escape_sequence() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            r#"format!("a\q{}", name)"#,
            expect![[r#"
                error: Invalid escape sequence '\q'
                format!("a\q{}", name)
                          ^^
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_macro() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "unknown!()",
            expect![[r#"
                error: Unknown macro 'unknown'
                unknown!()
                ^^^^^^^^
            "#]],
        );
    }

    // Asset macro tests

    #[test]
    fn accepts_asset_macro_with_string_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/logo.svg")"#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_asset_macro_with_nested_path() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/icons/star.svg")"#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_asset_macro_with_no_args() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "asset!()",
            expect![[r#"
                error: asset! takes exactly one argument, got 0
                asset!()
                ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_asset_macro_with_two_args() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/a", "/b")"#,
            expect![[r#"
                error: asset! takes exactly one argument, got 2
                asset!("/a", "/b")
                ^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_asset_macro_with_variable_arg() {
        reject(
            TypeRegistryBuilder::new(),
            &[("path", Ty::String)],
            "asset!(path)",
            expect![[r#"
                error: asset! argument must be a string literal
                asset!(path)
                       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_asset_macro_with_concat_arg() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/a" + "/b")"#,
            expect![[r#"
                error: asset! argument must be a string literal
                asset!("/a" + "/b")
                       ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_asset_macro_with_relative_path() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("logo.svg")"#,
            expect![[r#"
                error: invalid asset! path: path must start with '/'
                asset!("logo.svg")
                       ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_asset_macro_outside_project_root() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/../shared/logo.svg")"#,
            expect![[r#"String"#]],
        );
    }

    #[test]
    fn accepts_asset_macro_with_space_in_path() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/my logo.svg")"#,
            expect![[r#"String"#]],
        );
    }

    #[test]
    fn rejects_asset_macro_naming_a_directory() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/icons/..")"#,
            expect![[r#"
                error: invalid asset! path: path does not name a file
                asset!("/icons/..")
                       ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_asset_macro_with_invalid_escape_sequence() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("/img/\q.png")"#,
            expect![[r#"
                error: Invalid escape sequence '\q'
                asset!("/img/\q.png")
                             ^^
            "#]],
        );
    }

    #[test]
    fn rejects_asset_macro_with_empty_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            r#"asset!("")"#,
            expect![[r#"
                error: invalid asset! path: path cannot be empty
                asset!("")
                       ^^
            "#]],
        );
    }

    // Method call tests

    #[test]
    fn accepts_len_on_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.len()",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_len_on_int_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("numbers", Ty::array(Ty::Int))],
            "numbers.len()",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_len_in_comparison() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.len() == 0",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_len_on_non_array() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.len()",
            expect![[r#"
                error: Method 'len' is not available on type String
                name.len()
                ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_arguments_to_method_that_takes_none() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.len(1)",
            expect![[r#"
                error: Method 'len' expects 0 argument(s), got 1
                items.len(1)
                          ^
            "#]],
        );
    }

    #[test]
    fn rejects_error_inside_method_argument() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.len(missing)",
            expect![[r#"
                error: Undefined variable: missing
                items.len(missing)
                          ^^^^^^^

                error: Method 'len' expects 0 argument(s), got 1
                items.len(missing)
                          ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_method_on_array() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.foo()",
            expect![[r#"
                error: Method 'foo' is not available on type Array[String]
                items.foo()
                ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_enumerate_on_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.enumerate()",
            expect!["Array[Tuple[Int, String]]"],
        );
    }

    #[test]
    fn rejects_enumerate_with_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.enumerate(0)",
            expect![[r#"
                error: Method 'enumerate' expects 0 argument(s), got 1
                items.enumerate(0)
                                ^
            "#]],
        );
    }

    #[test]
    fn accepts_concat_on_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "[1, 2, 3].concat([4, 5])",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn accepts_concat_with_empty_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.concat([])",
            expect!["Array[String]"],
        );
    }

    #[test]
    fn rejects_concat_with_different_element_type() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.concat([1])",
            expect![[r#"
                error: Expected Array[String] got Array[Int]
                items.concat([1])
                             ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_slice_on_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.slice(1, items.len())",
            expect!["Array[String]"],
        );
    }

    #[test]
    fn rejects_slice_with_non_int_bounds() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            r#"items.slice("0", 1.5)"#,
            expect![[r#"
                error: Expected Int got String
                items.slice("0", 1.5)
                            ^^^

                error: Expected Int got Float
                items.slice("0", 1.5)
                                 ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_slice_with_one_argument() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.slice(1)",
            expect![[r#"
                error: Method 'slice' expects 2 argument(s), got 1
                items.slice(1)
                            ^
            "#]],
        );
    }

    #[test]
    fn rejects_concat_without_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.concat()",
            expect![[r#"
                error: Method 'concat' expects 1 argument(s), got 0
                items.concat()
                ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_concat_on_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.concat(name)",
            expect![[r#"
                error: Method 'concat' is not available on type String
                name.concat(name)
                ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_range() {
        accept(
            TypeRegistryBuilder::new(),
            &[("n", Ty::Int)],
            "0..n",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn accepts_inclusive_range() {
        accept(
            TypeRegistryBuilder::new(),
            &[("n", Ty::Int)],
            "1..=n",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn accepts_method_call_on_range() {
        accept(
            TypeRegistryBuilder::new(),
            &[("n", Ty::Int)],
            "(0..n).concat([n])",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn rejects_range_with_non_int_bounds() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name..1.5",
            expect![[r#"
                error: Expected Int got String
                name..1.5
                ^^^^

                error: Expected Int got Float
                name..1.5
                      ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_filter_with_lambda() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int)), ("min", Ty::Int)],
            "items.filter(|n| n > min)",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn accepts_all_with_lambda() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int)), ("min", Ty::Int)],
            "items.all(|n| n > min)",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_any_with_function_value() {
        accept(
            TypeRegistryBuilder::new(),
            &[
                ("items", Ty::array(Ty::String)),
                ("check", Ty::function([Ty::String], Ty::Bool)),
            ],
            "items.any(check)",
            expect!["Bool"],
        );
    }

    #[test]
    fn accepts_find_with_lambda() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int)), ("min", Ty::Int)],
            "items.find(|n| n > min)",
            expect!["Option[Int]"],
        );
    }

    #[test]
    fn rejects_find_with_lambda_that_gives_no_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.find(|s| s)",
            expect![[r#"
                error: Expected Fn[String, Bool] got Fn[String, String]
                items.find(|s| s)
                           ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_any_with_lambda_that_gives_no_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.any(|n| n)",
            expect![[r#"
                error: Expected Fn[Int, Bool] got Fn[Int, Int]
                items.any(|n| n)
                          ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_all_with_lambda_of_two_parameters() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.all(|a, b| true)",
            expect![[r#"
                error: Expected a lambda with 1 parameter(s), found 2
                items.all(|a, b| true)
                          ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_filter_with_lambda_that_gives_no_bool() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.filter(|n| n)",
            expect![[r#"
                error: Expected Fn[Int, Bool] got Fn[Int, Int]
                items.filter(|n| n)
                             ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_filter_with_mut_lambda() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.filter(mut |n: Int| -> Bool { true })",
            expect![[r#"
                error: Expected Fn[Int, Bool] got MutFn[Int, Bool]
                items.filter(mut |n: Int| -> Bool { true })
                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                warning: Unused variable n
                items.filter(mut |n: Int| -> Bool { true })
                                  ^
            "#]],
        );
    }

    #[test]
    fn rejects_filter_with_non_function() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.filter(1)",
            expect![[r#"
                error: Expected Fn[Int, Bool] got Int
                items.filter(1)
                             ^
            "#]],
        );
    }

    #[test]
    fn rejects_filter_with_lambda_of_two_parameters() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.filter(|a, b| true)",
            expect![[r#"
                error: Expected a lambda with 1 parameter(s), found 2
                items.filter(|a, b| true)
                             ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_map_with_lambda() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.map(|n| n.to_string())",
            expect!["Array[String]"],
        );
    }

    #[test]
    fn accepts_map_with_function_value() {
        accept(
            TypeRegistryBuilder::new(),
            &[
                ("items", Ty::array(Ty::Int)),
                ("half", Ty::function([Ty::Int], Ty::Float)),
            ],
            "items.map(half)",
            expect!["Array[Float]"],
        );
    }

    #[test]
    fn rejects_map_to_html() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.map(render |n| <b>{n.to_string()}</b>)",
            expect![[r#"
                error: Html is not allowed inside another type
                items.map(render |n| <b>{n.to_string()}</b>)
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_map_with_mut_lambda() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.map(mut |n: Int| -> Int { n })",
            expect![[r#"
                error: Expected Fn[Int, T] got MutFn[Int, Int]
                items.map(mut |n: Int| -> Int { n })
                          ^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_map_with_non_function() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.map(1)",
            expect![[r#"
                error: Expected Fn[Int, T] got Int
                items.map(1)
                          ^
            "#]],
        );
    }

    #[test]
    fn rejects_map_with_function_of_another_parameter() {
        reject(
            TypeRegistryBuilder::new(),
            &[
                ("items", Ty::array(Ty::Int)),
                ("shout", Ty::function([Ty::String], Ty::String)),
            ],
            "items.map(shout)",
            expect![[r#"
                error: Expected Fn[Int, T] got Fn[String, String]
                items.map(shout)
                          ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_map_with_lambda_of_two_parameters() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.map(|a, b| a)",
            expect![[r#"
                error: Expected a lambda with 1 parameter(s), found 2
                items.map(|a, b| a)
                          ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_option_map_with_lambda() {
        accept(
            TypeRegistryBuilder::new(),
            &[("found", Ty::option(Ty::Int))],
            "found.map(|n| n.to_string())",
            expect!["Option[String]"],
        );
    }

    #[test]
    fn accepts_option_map_with_function_value() {
        accept(
            TypeRegistryBuilder::new(),
            &[
                ("found", Ty::option(Ty::Int)),
                ("half", Ty::function([Ty::Int], Ty::Float)),
            ],
            "found.map(half)",
            expect!["Option[Float]"],
        );
    }

    #[test]
    fn accepts_option_map_chained_with_unwrap_or() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.get(0).map(|n| n + 1).unwrap_or(0)",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_option_map_to_html() {
        reject(
            TypeRegistryBuilder::new(),
            &[("found", Ty::option(Ty::Int))],
            "found.map(render |n| <b>{n.to_string()}</b>)",
            expect![[r#"
                error: Html is not allowed inside another type
                found.map(render |n| <b>{n.to_string()}</b>)
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_option_map_with_function_of_another_parameter() {
        reject(
            TypeRegistryBuilder::new(),
            &[
                ("found", Ty::option(Ty::Int)),
                ("shout", Ty::function([Ty::String], Ty::String)),
            ],
            "found.map(shout)",
            expect![[r#"
                error: Expected Fn[Int, T] got Fn[String, String]
                found.map(shout)
                          ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enumerate_on_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.enumerate()",
            expect![[r#"
                error: Method 'enumerate' is not available on type String
                name.enumerate()
                ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_get_on_array() {
        accept(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.get(0)",
            expect!["Option[String]"],
        );
    }

    #[test]
    fn accepts_get_chained_with_unwrap_or() {
        accept(
            TypeRegistryBuilder::new(),
            &[("rows", Ty::array(Ty::array(Ty::Int)))],
            "rows.get(1).unwrap_or([]).get(2).unwrap_or(0)",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_get_with_non_int_index() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            r#"items.get("0")"#,
            expect![[r#"
                error: Expected Int got String
                items.get("0")
                          ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_get_without_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::String))],
            "items.get()",
            expect![[r#"
                error: Method 'get' expects 1 argument(s), got 0
                items.get()
                ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_get_on_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.get(0)",
            expect![[r#"
                error: Method 'get' is not available on type String
                name.get(0)
                ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_unwrap_or_on_option() {
        accept(
            TypeRegistryBuilder::new(),
            &[("name", Ty::option(Ty::String))],
            r#"name.unwrap_or("anonymous")"#,
            expect!["String"],
        );
    }

    #[test]
    fn accepts_unwrap_or_with_default_inferred_from_option() {
        accept(
            TypeRegistryBuilder::new(),
            &[("maybe_items", Ty::option(Ty::array(Ty::Int)))],
            "maybe_items.unwrap_or([])",
            expect!["Array[Int]"],
        );
    }

    #[test]
    fn accepts_unwrap_or_on_nested_option() {
        accept(
            TypeRegistryBuilder::new(),
            &[("nested", Ty::option(Ty::option(Ty::Int)))],
            "nested.unwrap_or(None).unwrap_or(0)",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_unwrap_or_with_mismatched_default() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::option(Ty::Int))],
            r#"count.unwrap_or("zero")"#,
            expect![[r#"
                error: Expected Int got String
                count.unwrap_or("zero")
                                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unwrap_or_without_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::option(Ty::Int))],
            "count.unwrap_or()",
            expect![[r#"
                error: Method 'unwrap_or' expects 1 argument(s), got 0
                count.unwrap_or()
                ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unwrap_or_with_two_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::option(Ty::Int))],
            "count.unwrap_or(1, 2)",
            expect![[r#"
                error: Method 'unwrap_or' expects 1 argument(s), got 2
                count.unwrap_or(1, 2)
                                ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_error_inside_unwrap_or_argument() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::option(Ty::Int))],
            "count.unwrap_or(missing)",
            expect![[r#"
                error: Undefined variable: missing
                count.unwrap_or(missing)
                                ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unwrap_or_on_non_option() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.unwrap_or(0)",
            expect![[r#"
                error: Method 'unwrap_or' is not available on type Int
                count.unwrap_or(0)
                ^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    // Int to_string tests

    #[test]
    fn accepts_to_string_on_int() {
        accept(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.to_string()",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_to_string_in_concat() {
        accept(
            TypeRegistryBuilder::new(),
            &[("n", Ty::Int)],
            r#""Value: " + n.to_string()"#,
            expect!["String"],
        );
    }

    #[test]
    fn rejects_to_string_on_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.to_string()",
            expect![[r#"
                error: Method 'to_string' is not available on type String
                name.to_string()
                ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_to_string_on_array() {
        reject(
            TypeRegistryBuilder::new(),
            &[("items", Ty::array(Ty::Int))],
            "items.to_string()",
            expect![[r#"
                error: Method 'to_string' is not available on type Array[Int]
                items.to_string()
                ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    // Float to_int tests

    #[test]
    fn accepts_to_int_on_float() {
        accept(
            TypeRegistryBuilder::new(),
            &[("price", Ty::Float)],
            "price.to_int()",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_to_int_in_comparison() {
        accept(
            TypeRegistryBuilder::new(),
            &[("price", Ty::Float)],
            "price.to_int() == 5",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_to_int_on_int() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.to_int()",
            expect![[r#"
                error: Method 'to_int' is not available on type Int
                count.to_int()
                ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_to_int_on_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.to_int()",
            expect![[r#"
                error: Method 'to_int' is not available on type String
                name.to_int()
                ^^^^^^^^^^^^^
            "#]],
        );
    }

    // Int to_float tests

    #[test]
    fn accepts_to_float_on_int() {
        accept(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.to_float()",
            expect!["Float"],
        );
    }

    #[test]
    fn accepts_to_float_in_arithmetic() {
        accept(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int), ("rate", Ty::Float)],
            "count.to_float() + rate",
            expect!["Float"],
        );
    }

    #[test]
    fn rejects_to_float_on_float() {
        reject(
            TypeRegistryBuilder::new(),
            &[("price", Ty::Float)],
            "price.to_float()",
            expect![[r#"
                error: Method 'to_float' is not available on type Float
                price.to_float()
                ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_to_float_on_string() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name.to_float()",
            expect![[r#"
                error: Method 'to_float' is not available on type String
                name.to_float()
                ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_division_of_ints() {
        accept(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int), ("total", Ty::Int)],
            "count / total",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_division_of_floats() {
        accept(
            TypeRegistryBuilder::new(),
            &[("price", Ty::Float), ("rate", Ty::Float)],
            "price / rate",
            expect!["Float"],
        );
    }

    #[test]
    fn accepts_remainder_of_ints() {
        accept(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int), ("total", Ty::Int)],
            "count % total",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_division_of_int_by_float() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int), ("rate", Ty::Float)],
            "count / rate",
            expect![[r#"
                error: Cannot divide values of incompatible types: Int / Float
                count / rate
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_division_of_strings() {
        reject(
            TypeRegistryBuilder::new(),
            &[("name", Ty::String)],
            "name / name",
            expect![[r#"
                error: Cannot divide values of incompatible types: String / String
                name / name
                ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_remainder_of_floats() {
        reject(
            TypeRegistryBuilder::new(),
            &[("price", Ty::Float), ("rate", Ty::Float)],
            "price % rate",
            expect![[r#"
                error: Cannot take the remainder of Float % Float, only Int % Int is supported
                price % rate
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_remainder_of_int_by_float() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int), ("rate", Ty::Float)],
            "count % rate",
            expect![[r#"
                error: Cannot take the remainder of Int % Float, only Int % Int is supported
                count % rate
                ^^^^^^^^^^^^
            "#]],
        );
    }

    // Int is_multiple_of tests

    #[test]
    fn accepts_is_multiple_of_on_int() {
        accept(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.is_multiple_of(3)",
            expect!["Bool"],
        );
    }

    #[test]
    fn rejects_is_multiple_of_with_float_divisor() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.is_multiple_of(1.5)",
            expect![[r#"
                error: Expected Int got Float
                count.is_multiple_of(1.5)
                                     ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_is_multiple_of_without_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("count", Ty::Int)],
            "count.is_multiple_of()",
            expect![[r#"
                error: Method 'is_multiple_of' expects 1 argument(s), got 0
                count.is_multiple_of()
                ^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_is_multiple_of_on_float() {
        reject(
            TypeRegistryBuilder::new(),
            &[("price", Ty::Float)],
            "price.is_multiple_of(2)",
            expect![[r#"
                error: Method 'is_multiple_of' is not available on type Float
                price.is_multiple_of(2)
                ^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    // Method calls on literals

    #[test]
    fn accepts_to_string_on_int_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "42.to_string()",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_to_float_on_int_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "42.to_float()",
            expect!["Float"],
        );
    }

    #[test]
    fn accepts_to_int_on_float_literal() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "3.14.to_int()",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_len_on_array_expression() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "[1, 2, 3].len()",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_method_call_on_parenthesized_arithmetic() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "(1 + 2).to_string()",
            expect!["String"],
        );
    }

    #[test]
    fn accepts_call_to_registered_function() {
        accept(
            TestModuleBuilder::new().function("add_ten", [("x", Ty::Int)], Ty::Int),
            &[],
            "add_ten(10)",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_call_to_function_with_multiple_arguments() {
        accept(
            TestModuleBuilder::new().function(
                "clamp",
                [("value", Ty::Int), ("max", Ty::Int)],
                Ty::Int,
            ),
            &[],
            "clamp(10, 20)",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_call_to_function_with_no_arguments() {
        accept(
            TestModuleBuilder::new().function("zero", [], Ty::Int),
            &[],
            "zero()",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_call_to_undefined_function() {
        reject(
            TypeRegistryBuilder::new(),
            &[],
            "foo(10)",
            expect![[r#"
                error: Function foo is not defined
                foo(10)
                ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_call_with_too_few_arguments() {
        reject(
            TestModuleBuilder::new().function("add_ten", [("x", Ty::Int)], Ty::Int),
            &[],
            "add_ten()",
            expect![[r#"
                error: Function add_ten requires arguments: x
                add_ten()
                ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_call_with_too_many_arguments() {
        reject(
            TestModuleBuilder::new().function("add_ten", [("x", Ty::Int)], Ty::Int),
            &[],
            "add_ten(10, 20)",
            expect![[r#"
                error: Function add_ten expects 1 argument(s), got 2
                add_ten(10, 20)
                ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_call_with_mismatched_argument_type() {
        reject(
            TestModuleBuilder::new().function("add_ten", [("x", Ty::Int)], Ty::Int),
            &[],
            "add_ten(\"hello\")",
            expect![[r#"
                error: Expected Int got String
                add_ten("hello")
                        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_call_to_closure_variable() {
        accept(
            TypeRegistryBuilder::new(),
            &[("measure", Ty::function([Ty::String, Ty::Int], Ty::Int))],
            "measure(\"a\", 1)",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_closure_call_with_mismatched_argument_type() {
        reject(
            TypeRegistryBuilder::new(),
            &[("measure", Ty::function([Ty::String, Ty::Int], Ty::Int))],
            "measure(1, 1)",
            expect![[r#"
                error: Expected String got Int
                measure(1, 1)
                        ^
            "#]],
        );
    }

    #[test]
    fn rejects_closure_call_with_too_many_arguments() {
        reject(
            TypeRegistryBuilder::new(),
            &[("double", Ty::function([Ty::Int], Ty::Int))],
            "double(1, 2)",
            expect![[r#"
                error: Function double expects 1 argument(s), got 2
                double(1, 2)
                ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_lambda_without_context_when_annotated() {
        accept(
            TypeRegistryBuilder::new(),
            &[],
            "|n: Int| -> Int { n * 2 }",
            expect!["Fn[Int, Int]"],
        );
    }

    #[test]
    fn accepts_lambda_parameter_types_from_the_function_parameter() {
        accept(
            TestModuleBuilder::new().function(
                "apply",
                [("f", Ty::function([Ty::Int], Ty::Int))],
                Ty::Int,
            ),
            &[],
            "apply(|n| n + 1)",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_closure_variable_passed_to_function_parameter() {
        accept(
            TestModuleBuilder::new().function(
                "apply",
                [("f", Ty::function([Ty::Int], Ty::Int))],
                Ty::Int,
            ),
            &[("double", Ty::function([Ty::Int], Ty::Int))],
            "apply(double)",
            expect!["Int"],
        );
    }

    #[test]
    fn accepts_lambda_calling_closure_variable() {
        accept(
            TestModuleBuilder::new().function(
                "apply",
                [("f", Ty::function([Ty::Int], Ty::Int))],
                Ty::Int,
            ),
            &[("double", Ty::function([Ty::Int], Ty::Int))],
            "apply(|n| double(n) + 1)",
            expect!["Int"],
        );
    }

    #[test]
    fn rejects_lambda_body_that_does_not_fit_the_function_parameter() {
        reject(
            TestModuleBuilder::new().function(
                "apply",
                [("f", Ty::function([Ty::Int], Ty::Int))],
                Ty::Int,
            ),
            &[],
            "apply(|n| n.to_string())",
            expect![[r#"
                error: Expected Fn[Int, Int] got Fn[Int, String]
                apply(|n| n.to_string())
                      ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_lambda_with_more_parameters_than_the_function_parameter() {
        reject(
            TestModuleBuilder::new().function(
                "apply",
                [("f", Ty::function([Ty::Int], Ty::Int))],
                Ty::Int,
            ),
            &[],
            "apply(|a, b| a)",
            expect![[r#"
                error: Expected a lambda with 1 parameter(s), found 2
                apply(|a, b| a)
                      ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_closure_variable_of_another_function_type() {
        reject(
            TestModuleBuilder::new().function(
                "apply",
                [("f", Ty::function([Ty::Int], Ty::Int))],
                Ty::Int,
            ),
            &[("show", Ty::function([Ty::Int], Ty::String))],
            "apply(show)",
            expect![[r#"
                error: Expected Fn[Int, Int] got Fn[Int, String]
                apply(show)
                      ^^^^
            "#]],
        );
    }
}
