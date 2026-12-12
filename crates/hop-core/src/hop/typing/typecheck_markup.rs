use super::context::Context;
use super::{Type, TypedExpr};
use crate::definition_link::DefinitionLink;
use crate::document::CheapString;
use crate::hop::character_references::decode_character_references;
use crate::hop::parsing::{ParsedAttribute, ParsedExpr, ParsedMarkup};
use crate::hop::typing::type_error::{TypeError, TypeErrorKind};
use crate::hop::typing::typecheck_call::{
    Argument, CallArguments, Callee, NamedArgument, typecheck_call,
};
use crate::hop::typing::typecheck_expr::typecheck_expr;
use crate::hop::typing::variable_scope::{FunctionScopeEntry, ScopeEntry};
use crate::symbols::attribute_name::AttributeName;

pub fn typecheck_markup(markup: &ParsedMarkup, cx: &mut Context<'_>) -> Option<TypedExpr> {
    match markup {
        ParsedMarkup::Fragment { children, range: _ } => {
            let typed_children = children
                .iter()
                .filter_map(|child| typecheck_markup(child, cx))
                .collect();

            Some(TypedExpr::HtmlConcat {
                parts: typed_children,
            })
        }

        ParsedMarkup::Call {
            function_name,
            function_name_opening_range,
            function_name_closing_range,
            attributes,
            children,
            range: _,
        } => {
            // A tag pair passes its content as the argument `children`, a
            // fragment, even when the content is empty, while a self-closing
            // tag passes no `children`. Empty content has no range of its own,
            // so it is reported at the end tag that passes it.
            let content = children.as_ref().map(|content| {
                let range = match (content.first(), content.last(), function_name_closing_range) {
                    (Some(first), Some(last), _) => first.range().clone().to(last.range().clone()),
                    (_, _, Some(closing_range)) => closing_range.clone(),
                    (_, _, None) => function_name_opening_range.clone(),
                };
                ParsedExpr::Markup {
                    markup: Box::new(ParsedMarkup::Fragment {
                        children: content.clone(),
                        range,
                    }),
                }
            });

            let mut arguments: Vec<NamedArgument<'_>> = Vec::new();
            let mut spread = None;
            for attribute in attributes {
                let (name, name_range, argument) = match attribute {
                    ParsedAttribute::Expression {
                        name,
                        name_range,
                        value,
                    } => (name, name_range, Argument::Expression(value)),
                    ParsedAttribute::String {
                        name,
                        name_range,
                        value,
                        quoted_range,
                    } => (
                        name,
                        name_range,
                        Argument::Text(value, quoted_range.clone()),
                    ),
                    ParsedAttribute::KeyOnly { name, name_range } => {
                        (name, name_range, Argument::Bare(name_range.clone()))
                    }
                    // A second spread is reported with the rest it spreads, so
                    // the first is kept, as on an element and in a call
                    // expression.
                    ParsedAttribute::Spread { name, range } => {
                        if spread.is_none() {
                            spread = Some((name.clone(), range.clone()));
                        }
                        continue;
                    }
                };
                arguments.push(NamedArgument {
                    name: name.clone(),
                    range: name_range.clone(),
                    argument,
                });
            }

            if let Some(content) = &content {
                arguments.push(NamedArgument {
                    name: AttributeName::new(CheapString::new("children".to_string()))
                        .expect("children is an attribute name"),
                    range: content.range().clone(),
                    argument: Argument::Expression(content),
                });
            }

            let call = typecheck_call(
                Callee::Function {
                    owner: None,
                    name: function_name,
                    name_range: function_name_opening_range,
                    report_range: function_name_opening_range,
                    self_argument: None,
                },
                CallArguments::Named { arguments, spread },
                cx,
            );

            // The end tag names the function as much as the start tag does,
            // so it links to the declaration even when the call fails.
            if let Some(closing_range) = function_name_closing_range
                && let Some(ScopeEntry::Function(FunctionScopeEntry {
                    signature: Some(_),
                    range,
                })) = cx.scope.lookup(function_name.as_str())
            {
                cx.definition_links.push(DefinitionLink {
                    use_range: closing_range.clone(),
                    definition_range: range.clone(),
                });
            }
            let call = call?;

            // A markup call is inserted like an interpolation of the call, so
            // the value is used as is when it is Html and escaped when it is a
            // String.
            let return_type = call.typ();
            match return_type {
                Type::Html(_) => Some(call),
                Type::STRING => Some(TypedExpr::HtmlEscape {
                    expr: Box::new(call),
                }),
                _ => {
                    cx.errors.push(TypeError::new(
                        TypeErrorKind::InterpolationTypeMismatch { found: return_type },
                        function_name_opening_range.clone(),
                    ));
                    None
                }
            }
        }

        ParsedMarkup::Element {
            kind: element,
            tag_name,
            closing_tag_name,
            attributes,
            children,
            range: _,
        } => {
            if let Some(closing_tag_name) = closing_tag_name
                && element.is_void()
            {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::VoidElementWithEndTag {
                        tag: tag_name.to_cheap_string(),
                    },
                    closing_tag_name.clone(),
                ));
            }

            let content = closing_tag_name
                .as_ref()
                .filter(|_| !element.is_void())
                .map(|closing_tag_name| {
                    let range = match (children.first(), children.last()) {
                        (Some(first), Some(last)) => first.range().clone().to(last.range().clone()),
                        _ => closing_tag_name.clone(),
                    };
                    ParsedExpr::Markup {
                        markup: Box::new(ParsedMarkup::Fragment {
                            children: children.clone(),
                            range,
                        }),
                    }
                });

            let mut arguments: Vec<NamedArgument<'_>> = Vec::new();
            let mut spread = None;
            for attribute in attributes {
                let (name, name_range, argument) = match attribute {
                    ParsedAttribute::Expression {
                        name,
                        name_range,
                        value,
                    } => (name, name_range, Argument::Expression(value)),
                    ParsedAttribute::String {
                        name,
                        name_range,
                        value,
                        quoted_range,
                    } => (
                        name,
                        name_range,
                        Argument::Text(value, quoted_range.clone()),
                    ),
                    ParsedAttribute::KeyOnly { name, name_range } => {
                        (name, name_range, Argument::Bare(name_range.clone()))
                    }
                    // A second spread is reported with the rest it spreads, so
                    // the first is kept, as in a markup call and in a call
                    // expression.
                    ParsedAttribute::Spread { name, range } => {
                        if spread.is_none() {
                            spread = Some((name.clone(), range.clone()));
                        }
                        continue;
                    }
                };
                arguments.push(NamedArgument {
                    name: name.clone(),
                    range: name_range.clone(),
                    argument,
                });
            }

            if let Some(content) = &content {
                arguments.push(NamedArgument {
                    name: AttributeName::new(CheapString::new("children".to_string()))
                        .expect("children is an attribute name"),
                    range: content.range().clone(),
                    argument: Argument::Expression(content),
                });
            }

            typecheck_call(
                Callee::Element {
                    element,
                    tag_range: tag_name,
                },
                CallArguments::Named { arguments, spread },
                cx,
            )
        }

        ParsedMarkup::Interpolation {
            expression,
            range: _,
        } => {
            if let Some(typed_expr) = typecheck_expr(expression, None, cx) {
                let expr_type = typed_expr.typ();
                match expr_type {
                    Type::Html(_) => Some(typed_expr),
                    Type::STRING => Some(TypedExpr::HtmlEscape {
                        expr: Box::new(typed_expr),
                    }),
                    _ => {
                        cx.errors.push(TypeError::new(
                            TypeErrorKind::InterpolationTypeMismatch { found: expr_type },
                            expression.range().clone(),
                        ));
                        None
                    }
                }
            } else {
                None
            }
        }

        ParsedMarkup::Text { range } => Some(TypedExpr::HtmlText {
            value: decode_character_references(range, &mut |range| {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::InvalidCharacterReference {
                        reference: range.as_str().to_string(),
                    },
                    range,
                ));
            }),
        }),

        ParsedMarkup::Newline { .. } => Some(TypedExpr::HtmlText {
            value: CheapString::new(" ".to_string()),
        }),
    }
}
