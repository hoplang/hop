use crate::document::{CheapString, DocumentCursor, DocumentRange};
use crate::hop::parsing::token::LangTokenPair;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::ops::Bound;

use super::parse_error::{Emit, ErrorEmitted, OrEmit, ParseError, ParseErrorKind};
use super::parse_helpers::{
    expect_identifier, expect_token, int_literal_value, next_if_eq, next_if_map, parse_delimited,
    parse_delimited_list,
};
use super::parse_markup;
use super::parse_type::parse_type;
use super::parsed_expr::{
    Fixity, ParsedArguments, ParsedBinaryOp, ParsedBlock, ParsedExpr, ParsedFieldInitializer,
    ParsedLambdaParameter, ParsedLetBinding, ParsedMatchArm, ParsedNamedArgument, ParsedPattern,
    ParsedStatement, ParsedUnaryOp, Precedence,
};
use super::parsed_type::ParsedModifier;
use super::token::LangToken;
use super::tokenize_expr::{next, peek, peek2, peek3};

/// Restrictions on an expression that follow from where it sits. Compare
/// `Restrictions` in rustc and rust-analyzer.
#[derive(Debug, Clone, Copy)]
pub struct Restrictions {
    pub forbid_record_expressions: bool,
}

pub fn parse_expr(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
) -> Result<ParsedExpr, ErrorEmitted> {
    parse_expr_with(
        iter,
        comments,
        errors,
        Restrictions {
            forbid_record_expressions: false,
        },
    )
}

pub fn parse_expr_with(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    restrictions: Restrictions,
) -> Result<ParsedExpr, ErrorEmitted> {
    parse_binary(iter, comments, errors, restrictions, Bound::Unbounded)
}

fn parse_binary(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    restrictions: Restrictions,
    min_precedence: Bound<Precedence>,
) -> Result<ParsedExpr, ErrorEmitted> {
    let mut expr = parse_unary(iter, comments, errors, restrictions)?;
    let mut previous: Option<ParsedBinaryOp> = None;
    let mut chained_comparisons = Vec::new();
    while let Some((operator, _)) = next_if_map(iter, comments, errors, |token| {
        ParsedBinaryOp::from_token(&token)
            .filter(|operator| operator.precedence().satisfies(min_precedence))
    }) {
        let (_, right_bound) = operator.operand_bounds();
        let right = parse_binary(iter, comments, errors, restrictions, right_bound)?;
        let range = expr.range().clone().to(right.range().clone());
        if operator.fixity() == Fixity::None
            && previous
                .as_ref()
                .is_some_and(|previous| previous.precedence() == operator.precedence())
        {
            chained_comparisons.push((range.clone(), operator.precedence()));
        }
        expr = ParsedExpr::Binary {
            range,
            left: Box::new(expr),
            operator: operator.clone(),
            right: Box::new(right),
        };
        previous = Some(operator);
    }
    for (range, precedence) in chained_comparisons {
        let kind = match precedence {
            Precedence::Range => ParseErrorKind::ChainedRange,
            _ => ParseErrorKind::ChainedComparison,
        };
        let _ = errors.emit(kind, range);
    }
    Ok(expr)
}

fn parse_unary(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    restrictions: Restrictions,
) -> Result<ParsedExpr, ErrorEmitted> {
    if let Some(operator_range) = next_if_eq(iter, comments, errors, LangToken::Not) {
        let expr = parse_unary(iter, comments, errors, restrictions)?;
        Ok(ParsedExpr::Unary {
            range: operator_range.to(expr.range().clone()),
            operator: ParsedUnaryOp::LogicalNot,
            operand: Box::new(expr),
        })
    } else if let Some(operator_range) = next_if_eq(iter, comments, errors, LangToken::Minus) {
        let folded = if matches!(peek2(iter), Some((LangToken::Dot, _))) {
            None
        } else {
            next_if_map(iter, comments, errors, |token| match token {
                LangToken::IntLiteral(_) | LangToken::FloatLiteral(_) => Some(token),
                _ => None,
            })
        };
        if let Some((token, digits_range)) = folded {
            let range = operator_range.clone().to(digits_range.clone());
            match token {
                LangToken::IntLiteral(digits) => {
                    let value = int_literal_value(digits.as_str(), true).ok_or_else(|| {
                        errors.emit(ParseErrorKind::IntLiteralOutOfRange {}, range.clone())
                    })?;
                    Ok(ParsedExpr::IntLiteral {
                        value,
                        minus_range: Some(operator_range),
                        digits_range,
                        range,
                    })
                }
                LangToken::FloatLiteral(value) => Ok(ParsedExpr::FloatLiteral {
                    value: -value,
                    minus_range: Some(operator_range),
                    digits_range,
                    range,
                }),
                _ => unreachable!(),
            }
        } else {
            let expr = parse_unary(iter, comments, errors, restrictions)?;
            Ok(ParsedExpr::Unary {
                range: operator_range.to(expr.range().clone()),
                operator: ParsedUnaryOp::Minus,
                operand: Box::new(expr),
            })
        }
    } else {
        parse_primary(iter, comments, errors, restrictions)
    }
}

/// Parse a braced block after a left brace the caller has already consumed:
/// any number of `let` statements and expression statements followed by a
/// tail expression, then the right brace.
pub fn parse_block(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    left_brace: &DocumentRange,
) -> Result<ParsedBlock, ErrorEmitted> {
    let ((statements, tail), range) = parse_delimited(
        iter,
        comments,
        errors,
        LangTokenPair::Braces,
        left_brace,
        |iter, comments, errors| {
            let mut statements = Vec::new();
            loop {
                let Some(let_range) = next_if_eq(iter, comments, errors, LangToken::Let) else {
                    let expr = parse_expr(iter, comments, errors)?;
                    let Some(semicolon) = next_if_eq(iter, comments, errors, LangToken::Semicolon)
                    else {
                        return Ok((statements, expr));
                    };
                    if let Some((LangToken::RightBrace, _)) = peek(iter) {
                        return Err(
                            errors.emit(ParseErrorKind::BlockMissingTailExpression {}, semicolon)
                        );
                    }
                    statements.push(ParsedStatement::Expr {
                        range: expr.range().clone().to(semicolon),
                        expr,
                    });
                    continue;
                };
                let pattern = parse_pattern(iter, comments, errors)?;
                let var_type = if next_if_eq(iter, comments, errors, LangToken::Colon).is_some() {
                    Some(parse_type(iter, comments, errors)?)
                } else {
                    None
                };
                expect_token(iter, comments, errors, &LangToken::Assign)?;
                let value_expr = parse_expr(iter, comments, errors)?;
                let semicolon = expect_token(iter, comments, errors, &LangToken::Semicolon)?;
                if let Some((LangToken::RightBrace, _)) = peek(iter) {
                    return Err(
                        errors.emit(ParseErrorKind::BlockMissingTailExpression {}, semicolon)
                    );
                }
                statements.push(ParsedStatement::Let(Box::new(ParsedLetBinding {
                    range: let_range.to(semicolon),
                    pattern,
                    var_type,
                    value_expr,
                })));
            }
        },
    )?;
    Ok(ParsedBlock {
        statements,
        tail: Box::new(tail),
        range,
    })
}

pub fn parse_primary(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    restrictions: Restrictions,
) -> Result<ParsedExpr, ErrorEmitted> {
    let mut expr = if let Some(range) = next_if_eq(iter, comments, errors, LangToken::SelfValue) {
        ParsedExpr::VariableReference {
            value: VarName::self_value(),
            range,
        }
    } else if let Some((name, name_range)) =
        next_if_map(iter, comments, errors, LangToken::not_uppercase_identifier)
    {
        if let Some(bang_range) = next_if_eq(iter, comments, errors, LangToken::Not) {
            parse_macro(iter, comments, errors, name, name_range.to(bang_range))?
        } else if let Some(left_paren) = next_if_eq(iter, comments, errors, LangToken::LeftParen) {
            parse_call(iter, comments, errors, name, name_range, left_paren)?
        } else {
            ParsedExpr::VariableReference {
                value: VarName::new(name).or_emit(errors, &name_range)?,
                range: name_range,
            }
        }
    } else if let Some((name, name_range)) =
        next_if_map(iter, comments, errors, LangToken::uppercase_identifier)
    {
        if let Some(left_paren) = next_if_eq(iter, comments, errors, LangToken::LeftParen) {
            parse_call(iter, comments, errors, name, name_range, left_paren)?
        } else {
            let type_name = TypeName::new(name).or_emit(errors, &name_range)?;
            if next_if_eq(iter, comments, errors, LangToken::ColonColon).is_some() {
                if matches!(peek2(iter), Some((LangToken::LeftParen, _)))
                    && let Some((function_name, function_name_range)) =
                        next_if_map(iter, comments, errors, LangToken::not_uppercase_identifier)
                {
                    let left_paren = expect_token(iter, comments, errors, &LangToken::LeftParen)?;
                    let (args, parens) = parse_arguments(iter, comments, errors, left_paren)?;
                    let args = match args {
                        ParsedArguments::Named(named) => ParsedArguments::Named(
                            named
                                .into_iter()
                                .filter(|arg| match arg {
                                    ParsedNamedArgument::Value { .. } => true,
                                    ParsedNamedArgument::Spread { range, .. } => {
                                        let _ = errors.emit(
                                            ParseErrorKind::SpreadNotAllowedInAssociatedCall {},
                                            range.clone(),
                                        );
                                        false
                                    }
                                })
                                .collect(),
                        ),
                        positional @ ParsedArguments::Positional(_) => positional,
                    };
                    ParsedExpr::AssociatedCall {
                        type_name,
                        type_name_range: name_range.clone(),
                        name: FunctionName::new(function_name)
                            .or_emit(errors, &function_name_range)?,
                        name_range: function_name_range,
                        args,
                        range: name_range.to(parens),
                    }
                } else {
                    parse_enum(iter, comments, errors, type_name, name_range, restrictions)?
                }
            } else {
                parse_record(iter, comments, errors, type_name, name_range, restrictions)?
            }
        }
    } else if let Some((value, lit_range)) =
        next_if_map(iter, comments, errors, |token| match token {
            LangToken::StringLiteral(value) => Some(value),
            _ => None,
        })
    {
        ParsedExpr::StringLiteral {
            value,
            range: lit_range,
        }
    } else if let Some((value, lit_range)) =
        next_if_map(iter, comments, errors, |token| match token {
            LangToken::True => Some(true),
            LangToken::False => Some(false),
            _ => None,
        })
    {
        ParsedExpr::BoolLiteral {
            value,
            range: lit_range,
        }
    } else if let Some((digits, lit_range)) =
        next_if_map(iter, comments, errors, |token| match token {
            LangToken::IntLiteral(digits) => Some(digits),
            _ => None,
        })
    {
        let value = int_literal_value(digits.as_str(), false).ok_or_else(|| {
            errors.emit(ParseErrorKind::IntLiteralOutOfRange {}, lit_range.clone())
        })?;
        ParsedExpr::IntLiteral {
            value,
            minus_range: None,
            digits_range: lit_range.clone(),
            range: lit_range,
        }
    } else if let Some((value, lit_range)) =
        next_if_map(iter, comments, errors, |token| match token {
            LangToken::FloatLiteral(value) => Some(value),
            _ => None,
        })
    {
        ParsedExpr::FloatLiteral {
            value,
            minus_range: None,
            digits_range: lit_range.clone(),
            range: lit_range,
        }
    } else if let Some(left_bracket) = next_if_eq(iter, comments, errors, LangToken::LeftBracket) {
        let (elements, range) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Brackets,
            &left_bracket,
            &[],
            parse_expr,
        )?;
        ParsedExpr::Array { elements, range }
    } else if let Some(left_paren) = next_if_eq(iter, comments, errors, LangToken::LeftParen) {
        let mut trailing_comma = false;
        let (mut elements, parens) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Parens,
            &left_paren,
            &[],
            |iter, comments, errors| {
                let element = parse_expr(iter, comments, errors)?;
                trailing_comma = matches!(peek(iter), Some((LangToken::Comma, _)))
                    && matches!(peek2(iter), Some((LangToken::RightParen, _)));
                Ok(element)
            },
        )?;
        if elements.len() == 1 && !trailing_comma {
            elements.remove(0)
        } else {
            ParsedExpr::Tuple {
                elements,
                range: left_paren.to(parens),
            }
        }
    } else if let Some(match_range) = next_if_eq(iter, comments, errors, LangToken::Match) {
        parse_match(iter, comments, errors, match_range)?
    } else if let Some(for_range) = next_if_eq(iter, comments, errors, LangToken::For) {
        parse_for(iter, comments, errors, for_range)?
    } else if matches!(
        peek(iter),
        Some((LangToken::Pipe | LangToken::LogicalOr, _))
    ) {
        parse_lambda(iter, comments, errors, restrictions, None)?
    } else if let Some(mut_range) = next_if_eq(iter, comments, errors, LangToken::Mut) {
        parse_lambda(
            iter,
            comments,
            errors,
            restrictions,
            Some((ParsedModifier::Mut, mut_range)),
        )?
    } else if let Some(state_range) = next_if_eq(iter, comments, errors, LangToken::State) {
        parse_lambda(
            iter,
            comments,
            errors,
            restrictions,
            Some((ParsedModifier::State, state_range)),
        )?
    } else if let Some(some_range) = next_if_eq(iter, comments, errors, LangToken::Some) {
        let left_paren = expect_token(iter, comments, errors, &LangToken::LeftParen)?;
        let (value, parens) = parse_delimited(
            iter,
            comments,
            errors,
            LangTokenPair::Parens,
            &left_paren,
            parse_expr,
        )?;
        ParsedExpr::Option {
            value: Some(Box::new(value)),
            range: some_range.to(parens),
        }
    } else if let Some(none_range) = next_if_eq(iter, comments, errors, LangToken::None) {
        ParsedExpr::Option {
            value: None,
            range: none_range,
        }
    } else if let Some(left_brace) = next_if_eq(iter, comments, errors, LangToken::LeftBrace) {
        let block = parse_block(iter, comments, errors, &left_brace)?;
        if block.statements.is_empty() {
            *block.tail
        } else {
            ParsedExpr::Block { block }
        }
    } else if let Some(left_angle) = next_if_eq(iter, comments, errors, LangToken::LessThan) {
        parse_markup::parse_markup_expr(iter, comments, errors, left_angle)?
    } else {
        return Err(match peek(iter) {
            Some((LangToken::Let, token_range)) => {
                errors.emit(ParseErrorKind::LetOutsideBlock {}, token_range)
            }
            Some((token, token_range)) => {
                errors.emit(ParseErrorKind::UnexpectedToken { token }, token_range)
            }
            None => errors.emit(ParseErrorKind::UnexpectedEof {}, iter.eof_range()),
        });
    };
    while next_if_eq(iter, comments, errors, LangToken::Dot).is_some() {
        let (field_name, field_range) = expect_identifier(iter, comments, errors)?;
        if let Some(left_paren) = next_if_eq(iter, comments, errors, LangToken::LeftParen) {
            let (args, parens) = parse_delimited_list(
                iter,
                comments,
                errors,
                LangTokenPair::Parens,
                &left_paren,
                &[],
                parse_expr,
            )?;
            expr = ParsedExpr::MethodCall {
                range: expr.range().clone().to(parens),
                receiver: Box::new(expr),
                method: FieldName::new(field_name).or_emit(errors, &field_range)?,
                method_range: field_range,
                args,
            };
        } else {
            expr = ParsedExpr::FieldAccess {
                range: expr.range().clone().to(field_range.clone()),
                record: Box::new(expr),
                field: FieldName::new(field_name).or_emit(errors, &field_range)?,
            };
        }
    }
    Ok(expr)
}

/// Parse a call's argument list from a `(` the caller has already consumed.
fn parse_call(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    name: CheapString,
    name_range: DocumentRange,
    left_paren: DocumentRange,
) -> Result<ParsedExpr, ErrorEmitted> {
    let (args, parens) = parse_arguments(iter, comments, errors, left_paren)?;
    Ok(ParsedExpr::Call {
        name: FunctionName::new(name).or_emit(errors, &name_range)?,
        name_range: name_range.clone(),
        args,
        range: name_range.to(parens),
    })
}

fn parse_arguments(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    left_paren: DocumentRange,
) -> Result<(ParsedArguments, DocumentRange), ErrorEmitted> {
    /// An argument as written, before the first one decides whether the
    /// call passes its arguments by position or by name.
    enum WrittenArgument {
        Positional(ParsedExpr),
        Named(ParsedNamedArgument),
    }
    let (args, parens) = parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Parens,
        &left_paren,
        &[],
        |iter, comments, errors| {
            if let Some(dots) = next_if_eq(iter, comments, errors, LangToken::DotDotDot) {
                let (name, name_range) = expect_identifier(iter, comments, errors)?;
                let name = VarName::new(name).or_emit(errors, &name_range)?;
                return Ok(WrittenArgument::Named(ParsedNamedArgument::Spread {
                    name,
                    range: dots.to(name_range),
                }));
            }
            let name = match (peek(iter), peek2(iter)) {
                (Some((LangToken::Identifier(_), _)), Some((LangToken::Colon, _))) => {
                    let (name, name_range) = expect_identifier(iter, comments, errors)?;
                    let name = VarName::new(name).or_emit(errors, &name_range)?;
                    expect_token(iter, comments, errors, &LangToken::Colon)?;
                    Some((AttributeName::from(name), name_range))
                }
                // A name that is not a variable name, such as `aria-label`,
                // is quoted, and must be an attribute name.
                (
                    Some((LangToken::StringLiteral(value), name_range)),
                    Some((LangToken::Colon, _)),
                ) => {
                    next(iter, comments, errors);
                    let name = AttributeName::new(CheapString::new(value.as_raw_str().to_string()))
                        .or_emit(errors, &name_range)?;
                    expect_token(iter, comments, errors, &LangToken::Colon)?;
                    Some((name, name_range))
                }
                _ => None,
            };
            let value = parse_expr(iter, comments, errors)?;
            Ok(match name {
                Some((name, name_range)) => WrittenArgument::Named(ParsedNamedArgument::Value {
                    name,
                    name_range,
                    value,
                }),
                None => WrittenArgument::Positional(value),
            })
        },
    )?;
    let is_named = matches!(args.first(), Some(WrittenArgument::Named(_)));
    let mut positional = Vec::new();
    let mut named = Vec::new();
    for arg in args {
        match (is_named, arg) {
            (false, WrittenArgument::Positional(value)) => positional.push(value),
            (true, WrittenArgument::Named(arg)) => named.push(arg),
            (_, arg) => {
                let _ = errors.emit(
                    ParseErrorKind::MixedNamedAndPositionalArguments {},
                    match arg {
                        WrittenArgument::Positional(value) => value.range().clone(),
                        WrittenArgument::Named(ParsedNamedArgument::Value {
                            name_range,
                            value,
                            ..
                        }) => name_range.to(value.range().clone()),
                        WrittenArgument::Named(ParsedNamedArgument::Spread { range, .. }) => range,
                    },
                );
            }
        }
    }
    let args = if is_named {
        ParsedArguments::Named(named)
    } else {
        ParsedArguments::Positional(positional)
    };
    Ok((args, parens))
}

fn parse_macro(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    macro_name: CheapString,
    subject_range: DocumentRange,
) -> Result<ParsedExpr, ErrorEmitted> {
    let left_paren = expect_token(iter, comments, errors, &LangToken::LeftParen)?;
    let (args, parens) = parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Parens,
        &left_paren,
        &[],
        parse_expr,
    )?;
    Ok(ParsedExpr::Macro {
        name: macro_name,
        subject_range: subject_range.clone(),
        args,
        range: subject_range.to(parens),
    })
}

fn parse_record(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    type_name: TypeName,
    type_name_range: DocumentRange,
    restrictions: Restrictions,
) -> Result<ParsedExpr, ErrorEmitted> {
    enum Entry {
        Field(ParsedFieldInitializer),
        Spread(ParsedExpr, DocumentRange),
    }
    let left_brace = match next_if_field_list(iter, comments, errors, restrictions) {
        Some(left_brace) => left_brace,
        // A bare type name is not an expression, so the record expression
        // is the problem rather than the `{` that was left for the block.
        None if restrictions.forbid_record_expressions
            && matches!(peek(iter), Some((LangToken::LeftBrace, _))) =>
        {
            return Err(errors.emit(ParseErrorKind::RecordNotAllowedHere {}, type_name_range));
        }
        None => expect_token(iter, comments, errors, &LangToken::LeftBrace)?,
    };
    let (entries, braces) = parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Braces,
        &left_brace,
        &[],
        |iter, comments, errors| {
            if let Some(spread_range) = next_if_eq(iter, comments, errors, LangToken::DotDotDot) {
                let subject = parse_expr(iter, comments, errors)?;
                let spread_range = spread_range.to(subject.range().clone());
                return Ok(Entry::Spread(subject, spread_range));
            }
            let (field_name, field_name_range) = expect_identifier(iter, comments, errors)?;
            let value = if next_if_eq(iter, comments, errors, LangToken::Colon).is_some() {
                parse_expr(iter, comments, errors)?
            } else {
                ParsedExpr::VariableReference {
                    value: VarName::new(field_name.clone()).or_emit(errors, &field_name_range)?,
                    range: field_name_range.clone(),
                }
            };
            Ok(Entry::Field(ParsedFieldInitializer {
                name: FieldName::new(field_name).or_emit(errors, &field_name_range)?,
                name_range: field_name_range,
                value,
            }))
        },
    )?;
    let mut fields = Vec::new();
    let mut spread = None;
    for entry in entries {
        match entry {
            Entry::Field(field) => fields.push(field),
            Entry::Spread(subject, spread_range) => {
                if spread.is_some() {
                    return Err(errors.emit(ParseErrorKind::DuplicateSpreadInRecord, spread_range));
                }
                spread = Some(Box::new(subject));
            }
        }
    }
    let range = type_name_range.clone().to(braces);
    if restrictions.forbid_record_expressions {
        let _ = errors.emit(ParseErrorKind::RecordNotAllowedHere {}, range.clone());
    }
    Ok(ParsedExpr::Record {
        type_name,
        type_name_range,
        fields,
        spread,
        range,
    })
}

fn parse_enum(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    type_name: TypeName,
    type_name_range: DocumentRange,
    restrictions: Restrictions,
) -> Result<ParsedExpr, ErrorEmitted> {
    let (variant_name, variant_range) = expect_identifier(iter, comments, errors)?;
    let (fields, end_range) = if let Some(left_delim) =
        next_if_field_list(iter, comments, errors, restrictions)
    {
        let (fields, braces) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Braces,
            &left_delim,
            &[],
            |iter, comments, errors| {
                if let Some(spread_range) = next_if_eq(iter, comments, errors, LangToken::DotDotDot)
                {
                    return Err(errors.emit(ParseErrorKind::SpreadNotAllowedInEnum, spread_range));
                }
                let (field_name, field_name_range) = expect_identifier(iter, comments, errors)?;
                let value = if next_if_eq(iter, comments, errors, LangToken::Colon).is_some() {
                    parse_expr(iter, comments, errors)?
                } else {
                    ParsedExpr::VariableReference {
                        value: VarName::new(field_name.clone())
                            .or_emit(errors, &field_name_range)?,
                        range: field_name_range.clone(),
                    }
                };
                Ok(ParsedFieldInitializer {
                    name: FieldName::new(field_name).or_emit(errors, &field_name_range)?,
                    name_range: field_name_range,
                    value,
                })
            },
        )?;
        if restrictions.forbid_record_expressions {
            let _ = errors.emit(
                ParseErrorKind::RecordNotAllowedHere {},
                type_name_range.clone().to(braces.clone()),
            );
        }
        (fields, braces)
    } else {
        (Vec::new(), variant_range.clone())
    };
    Ok(ParsedExpr::Enum {
        type_name,
        variant_name: TypeName::new(variant_name).or_emit(errors, &variant_range)?,
        fields,
        constructor_range: type_name_range.clone().to(variant_range.clone()),
        type_name_range: type_name_range.clone(),
        range: type_name_range.to(end_range),
    })
}

/// Consume the `{` that starts a field list of a record or enum expression.
///
/// Where record expressions are forbidden the `{` is left alone, since it
/// belongs to the block after the expression, unless what follows it can
/// only be a field list: `{ x,`, `{ x:`, or `{ ...`. The caller then
/// parses the expression anyway, so that the parse resumes after it, and
/// reports it.
fn next_if_field_list(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    restrictions: Restrictions,
) -> Option<DocumentRange> {
    if restrictions.forbid_record_expressions {
        let likely_field_list = matches!(peek(iter), Some((LangToken::LeftBrace, _)))
            && match peek2(iter) {
                Some((LangToken::DotDotDot, _)) => true,
                Some((LangToken::Identifier(_), _)) => {
                    matches!(peek3(iter), Some((LangToken::Comma | LangToken::Colon, _)))
                }
                _ => false,
            };
        if !likely_field_list {
            return None;
        }
    }
    next_if_eq(iter, comments, errors, LangToken::LeftBrace)
}

fn parse_for(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    for_range: DocumentRange,
) -> Result<ParsedExpr, ErrorEmitted> {
    let pattern = parse_pattern(iter, comments, errors)?;
    expect_token(iter, comments, errors, &LangToken::In)?;
    let source = parse_expr_with(
        iter,
        comments,
        errors,
        Restrictions {
            forbid_record_expressions: true,
        },
    )?;
    let key = match next_if_map(iter, comments, errors, |token| match token {
        LangToken::Identifier(name) if name.as_str() == "key" => Some(()),
        _ => None,
    }) {
        Some(_) => Some(Box::new(parse_expr_with(
            iter,
            comments,
            errors,
            Restrictions {
                forbid_record_expressions: true,
            },
        )?)),
        None => None,
    };
    let left_brace = expect_token(iter, comments, errors, &LangToken::LeftBrace)?;
    let body = parse_block(iter, comments, errors, &left_brace)?;
    Ok(ParsedExpr::For {
        pattern: Box::new(pattern),
        source: Box::new(source),
        key,
        range: for_range.to(body.range.clone()),
        body,
    })
}

fn parse_lambda(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    restrictions: Restrictions,
    modifier: Option<(ParsedModifier, DocumentRange)>,
) -> Result<ParsedExpr, ErrorEmitted> {
    let (params, params_range) =
        if let Some(range) = next_if_eq(iter, comments, errors, LangToken::LogicalOr) {
            (Vec::new(), range)
        } else {
            let left_pipe = expect_token(iter, comments, errors, &LangToken::Pipe)?;
            let mut params = Vec::new();
            loop {
                if let Some(right_pipe) = next_if_eq(iter, comments, errors, LangToken::Pipe) {
                    break (params, left_pipe.to(right_pipe));
                }
                let pattern = parse_pattern(iter, comments, errors)?;
                let var_type = if next_if_eq(iter, comments, errors, LangToken::Colon).is_some() {
                    Some(parse_type(iter, comments, errors)?)
                } else {
                    None
                };
                params.push(ParsedLambdaParameter { pattern, var_type });
                if let Some(right_pipe) = next_if_eq(iter, comments, errors, LangToken::Pipe) {
                    break (params, left_pipe.to(right_pipe));
                }
                expect_token(iter, comments, errors, &LangToken::Comma)?;
            }
        };
    let start = modifier
        .as_ref()
        .map_or(params_range, |(_, range)| range.clone());
    if next_if_eq(iter, comments, errors, LangToken::Arrow).is_some() {
        let return_type = parse_type(iter, comments, errors)?;
        let left_brace = expect_token(iter, comments, errors, &LangToken::LeftBrace)?;
        let block = parse_block(iter, comments, errors, &left_brace)?;
        Ok(ParsedExpr::Lambda {
            range: start.to(block.range.clone()),
            modifier,
            params,
            return_type: Some(Box::new(return_type)),
            body: Box::new(if block.statements.is_empty() {
                *block.tail
            } else {
                ParsedExpr::Block { block }
            }),
        })
    } else {
        let body = parse_expr_with(iter, comments, errors, restrictions)?;
        Ok(ParsedExpr::Lambda {
            range: start.to(body.range().clone()),
            modifier,
            params,
            return_type: None,
            body: Box::new(body),
        })
    }
}

fn parse_match(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    match_range: DocumentRange,
) -> Result<ParsedExpr, ErrorEmitted> {
    let subject = parse_expr_with(
        iter,
        comments,
        errors,
        Restrictions {
            forbid_record_expressions: true,
        },
    )?;
    let left_brace = expect_token(iter, comments, errors, &LangToken::LeftBrace)?;
    let (arms, braces) = parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Braces,
        &left_brace,
        &[],
        |iter, comments, errors| {
            let pattern = parse_pattern(iter, comments, errors)?;
            expect_token(iter, comments, errors, &LangToken::FatArrow)?;
            let body = parse_expr(iter, comments, errors)?;
            Ok(ParsedMatchArm { pattern, body })
        },
    )?;
    Ok(ParsedExpr::Match {
        subject: Box::new(subject),
        arms,
        range: match_range.to(braces),
    })
}

pub fn parse_pattern(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
) -> Result<ParsedPattern, ErrorEmitted> {
    if let Some(pattern_range) = next_if_eq(iter, comments, errors, LangToken::Underscore) {
        return Ok(ParsedPattern::Wildcard {
            range: pattern_range,
        });
    }
    if let Some(range) = next_if_eq(iter, comments, errors, LangToken::True) {
        return Ok(ParsedPattern::BoolTrue { range });
    }
    if let Some(range) = next_if_eq(iter, comments, errors, LangToken::False) {
        return Ok(ParsedPattern::BoolFalse { range });
    }
    let minus_range = next_if_eq(iter, comments, errors, LangToken::Minus);
    if let Some((digits, digits_range)) = next_if_map(iter, comments, errors, |token| match token {
        LangToken::IntLiteral(digits) => Some(digits),
        _ => None,
    }) {
        let range = match &minus_range {
            Some(minus) => minus.clone().to(digits_range.clone()),
            None => digits_range.clone(),
        };
        let value = int_literal_value(digits.as_str(), minus_range.is_some())
            .ok_or_else(|| errors.emit(ParseErrorKind::IntLiteralOutOfRange {}, range.clone()))?;
        return Ok(ParsedPattern::IntLiteral {
            value,
            minus_range,
            digits_range,
            range,
        });
    }
    if minus_range.is_some() {
        return Err(match peek(iter) {
            Some((token, range)) => errors.emit(ParseErrorKind::UnexpectedToken { token }, range),
            None => errors.emit(ParseErrorKind::UnexpectedEof {}, iter.eof_range()),
        });
    }
    if let Some((value, range)) = next_if_map(iter, comments, errors, |token| match token {
        LangToken::StringLiteral(value) => Some(value),
        _ => None,
    }) {
        return Ok(ParsedPattern::StringLiteral { value, range });
    }
    if let Some(range) = next_if_eq(iter, comments, errors, LangToken::None) {
        return Ok(ParsedPattern::OptionNone { range });
    }
    if let Some(some_range) = next_if_eq(iter, comments, errors, LangToken::Some) {
        let left_paren = expect_token(iter, comments, errors, &LangToken::LeftParen)?;
        let (inner_pattern, parens) = parse_delimited(
            iter,
            comments,
            errors,
            LangTokenPair::Parens,
            &left_paren,
            parse_pattern,
        )?;
        return Ok(ParsedPattern::OptionSome {
            inner: Box::new(inner_pattern),
            range: some_range.to(parens),
        });
    }
    if let Some(left_paren) = next_if_eq(iter, comments, errors, LangToken::LeftParen) {
        let mut trailing_comma = false;
        let (mut args, parens) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Parens,
            &left_paren,
            &[],
            |iter, comments, errors| {
                let pattern = parse_pattern(iter, comments, errors)?;
                trailing_comma = matches!(peek(iter), Some((LangToken::Comma, _)))
                    && matches!(peek2(iter), Some((LangToken::RightParen, _)));
                Ok(pattern)
            },
        )?;
        if args.len() == 1 && !trailing_comma {
            return Ok(args.remove(0));
        }
        return Ok(ParsedPattern::Tuple {
            args,
            range: left_paren.to(parens),
        });
    }
    if let Some((type_name_str, type_name_range)) =
        next_if_map(iter, comments, errors, LangToken::uppercase_identifier)
    {
        if next_if_eq(iter, comments, errors, LangToken::ColonColon).is_some() {
            let (variant_name, variant_range) = expect_identifier(iter, comments, errors)?;
            let variant_name = TypeName::new(variant_name).or_emit(errors, &variant_range)?;

            let (fields, end_range) = if let Some(left_brace) =
                next_if_eq(iter, comments, errors, LangToken::LeftBrace)
            {
                parse_delimited_list(
                    iter,
                    comments,
                    errors,
                    LangTokenPair::Braces,
                    &left_brace,
                    &[],
                    |iter, comments, errors| {
                        let (name, field_range) = expect_identifier(iter, comments, errors)?;
                        let field_name =
                            FieldName::new(name.clone()).or_emit(errors, &field_range)?;
                        let pattern =
                            if next_if_eq(iter, comments, errors, LangToken::Colon).is_some() {
                                parse_pattern(iter, comments, errors)?
                            } else {
                                ParsedPattern::Binding {
                                    name: VarName::new(name).or_emit(errors, &field_range)?,
                                    range: field_range.clone(),
                                }
                            };
                        Ok((field_name, field_range, pattern))
                    },
                )?
            } else {
                (Vec::new(), variant_range.clone())
            };

            return Ok(ParsedPattern::EnumVariant {
                type_name: TypeName::new(type_name_str).or_emit(errors, &type_name_range)?,
                type_name_range: type_name_range.clone(),
                variant_name,
                fields,
                constructor_range: type_name_range.clone().to(variant_range),
                range: type_name_range.to(end_range),
            });
        }
        let left_brace = expect_token(iter, comments, errors, &LangToken::LeftBrace)?;
        let (fields, braces) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Braces,
            &left_brace,
            &[],
            |iter, comments, errors| {
                let (name, field_range) = expect_identifier(iter, comments, errors)?;
                let pattern = if next_if_eq(iter, comments, errors, LangToken::Colon).is_some() {
                    parse_pattern(iter, comments, errors)?
                } else {
                    ParsedPattern::Binding {
                        name: VarName::new(name.clone()).or_emit(errors, &field_range)?,
                        range: field_range.clone(),
                    }
                };
                let field_name = FieldName::new(name).or_emit(errors, &field_range)?;
                Ok((field_name, field_range, pattern))
            },
        )?;
        return Ok(ParsedPattern::Record {
            type_name: TypeName::new(type_name_str).or_emit(errors, &type_name_range)?,
            type_name_range: type_name_range.clone(),
            fields,
            range: type_name_range.to(braces),
        });
    }
    let (var_name, var_range) = expect_identifier(iter, comments, errors)?;
    Ok(ParsedPattern::Binding {
        name: VarName::new(var_name).or_emit(errors, &var_range)?,
        range: var_range,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::document_annotator::DocumentAnnotator;
    use crate::document_id::DocumentId;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    fn accept(input: &str, expected: Expect) {
        let document_id = DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap());
        let mut iter = DocumentCursor::new(document_id, input.to_string());
        let mut comments = Vec::new();
        let mut errors = Vec::new();
        let Ok(result) = parse_expr(&mut iter, &mut comments, &mut errors) else {
            panic!("expected expression to parse, got errors: {errors:?}");
        };
        expected.assert_eq(&format!("{result}\n"));
    }

    fn reject(input: &str, expected: Expect) {
        let document_id = DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap());
        let mut iter = DocumentCursor::new(document_id, input.to_string());
        let mut comments = Vec::new();
        let mut errors = Vec::new();
        let result = parse_expr(&mut iter, &mut comments, &mut errors);
        if errors.is_empty() {
            panic!("expected parse errors but got none");
        }
        let rendered = DocumentAnnotator::new()
            .with_severity_label()
            .without_location()
            .without_line_numbers()
            .annotate(errors.iter().map(|e| e.to_diagnostic()))
            .render();
        let actual = match result {
            Ok(expr) => format!("-- errors --\n{rendered}-- ast --\n{expr}\n"),
            Err(_) => format!("-- errors --\n{rendered}"),
        };
        expected.assert_eq(&actual);
    }

    #[test]
    fn accepts_record_expression_with_single_field() {
        accept(
            r#"User {name: "John"}"#,
            expect![[r#"
                User {name: "John"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_multiple_fields() {
        accept(
            r#"User {name: "John", age: 30, active: true}"#,
            expect![[r#"
                User {name: "John", age: 30, active: true}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_no_fields() {
        accept(
            "Empty {}",
            expect![[r#"
                Empty {}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_trailing_comma() {
        accept(
            r#"User {name: "John", age: 30,}"#,
            expect![[r#"
                User {name: "John", age: 30}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_multiline_fields() {
        accept(
            indoc! {r#"
                User {
                  name: "John",
                }
            "#},
            expect![[r#"
                User {name: "John"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_nested_records() {
        accept(
            r#"Wrapper {inner: Inner {value: 42}}"#,
            expect![[r#"
                Wrapper {inner: Inner {value: 42}}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_expression_values() {
        accept(
            "Point {x: a + b, y: c * 2}",
            expect![[r#"
                Point {x: add(a, b), y: mul(c, 2)}
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_when_closing_brace_is_missing() {
        reject(
            r#"User {name: "John""#,
            expect![[r#"
                -- errors --
                error: Unmatched '{'
                User {name: "John"
                     ^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_when_colon_is_missing() {
        reject(
            r#"User {name "John"}"#,
            expect![[r#"
                -- errors --
                error: Expected token ',' but got '"John"'
                User {name "John"}
                           ^^^^^^
                -- ast --
                User {name: name}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_shorthand_field() {
        accept(
            r#"Item {id, label: "A"}"#,
            expect![[r#"
                Item {id: id, label: "A"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_only_shorthand_fields() {
        accept(
            r#"Item {id, label,}"#,
            expect![[r#"
                Item {id: id, label: label}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_and_shorthand_field() {
        accept(
            r#"Item {label, ...base}"#,
            expect![[r#"
                Item {...base, label: label}
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_shorthand_fields_as_match_subject() {
        reject(
            r#"match Item {id, label} { _ => 1 }"#,
            expect![[r#"
                -- errors --
                error: A record or enum expression is not allowed here: surround it with parentheses
                match Item {id, label} { _ => 1 }
                      ^^^^^^^^^^^^^^^^
                -- ast --
                match Item {id: id, label: label} {
                  _ => 1,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_braces_single_field() {
        accept(
            r#"User {name: "John"}"#,
            expect![[r#"
                User {name: "John"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_braces_multiple_fields() {
        accept(
            r#"User {name: "John", age: 30}"#,
            expect![[r#"
                User {name: "John", age: 30}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_braces_no_fields() {
        accept(
            "Empty {}",
            expect![[r#"
                Empty {}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_braces_trailing_comma() {
        accept(
            r#"User {name: "John",}"#,
            expect![[r#"
                User {name: "John"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_first() {
        accept(
            r#"User {...base, name: "John"}"#,
            expect![[r#"
                User {...base, name: "John"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_last_canonicalized_to_first() {
        accept(
            r#"User {name: "John", ...base}"#,
            expect![[r#"
                User {...base, name: "John"}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_only_spread() {
        accept(
            "User {...base}",
            expect![[r#"
                User {...base}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_of_field_access() {
        accept(
            "State {...app.inner, num: 1}",
            expect![[r#"
                State {...app.inner, num: 1}
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_with_spread_and_trailing_comma() {
        accept(
            r#"User {...base, name: "John",}"#,
            expect![[r#"
                User {...base, name: "John"}
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_two_spreads() {
        reject(
            "User {...a, ...b}",
            expect![[r#"
                -- errors --
                error: At most one spread is allowed in a record expression
                User {...a, ...b}
                            ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_spread_missing_subject() {
        reject(
            "User {...}",
            expect![[r#"
                -- errors --
                error: Unexpected token '}'
                User {...}
                         ^
                -- ast --
                User {}
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_with_spread() {
        reject(
            r#"match x {User {...y} => "a"}"#,
            expect![[r#"
                -- errors --
                error: Expected identifier but got '...'
                match x {User {...y} => "a"}
                               ^^^
                -- ast --
                match x {
                  User => "a",
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_mismatched_brace_paren() {
        reject(
            r#"Foo {bar: "baz")"#,
            expect![[r#"
                -- errors --
                error: Expected token '}' but got ')'
                Foo {bar: "baz")
                               ^
            "#]],
        );
    }

    #[test]
    fn accepts_empty_fragment() {
        accept(
            "<></>",
            expect![[r#"
                fragment()
            "#]],
        );
    }

    #[test]
    fn accepts_comments_in_expression() {
        accept(
            "x // this is a comment\n== y",
            expect![[r#"
                eq(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_comments_between_tokens() {
        accept(
            "// leading comment\nx + // middle\ny // trailing",
            expect![[r#"
                add(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_comments_in_array() {
        accept(
            "[1, // comment\n2, 3]",
            expect![[r#"
                [1, 2, 3]
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_array_bracket_is_unmatched() {
        reject(
            "[foo, bar == [foo, bar]",
            expect![[r#"
                -- errors --
                error: Unmatched '['
                [foo, bar == [foo, bar]
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_array_has_invalid_token_after_comma() {
        reject(
            "[foo, bar, == [foo, bar]",
            expect![[r#"
                -- errors --
                error: Unexpected token '=='
                [foo, bar, == [foo, bar]
                           ^^
                -- ast --
                [foo, bar, bar]
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_array_closing_bracket_is_missing() {
        reject(
            "[1,2",
            expect![[r#"
                -- errors --
                error: Unmatched '['
                [1,2
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_array_has_unexpected_token_instead_of_bracket() {
        reject(
            "[1,2 id",
            expect![[r#"
                -- errors --
                error: Unmatched '['
                [1,2 id
                ^

                error: Expected token ',' but got 'id'
                [1,2 id
                     ^^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_field_access_ends_with_dot() {
        reject(
            "user == user.",
            expect![[r#"
                -- errors --
                error: Unexpected end of expression
                user == user.
                             ^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_field_name_is_number() {
        reject(
            "user.123",
            expect![[r#"
                -- errors --
                error: Expected identifier but got '123'
                user.123
                     ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_starting_with_operator() {
        reject(
            "== x",
            expect![[r#"
                -- errors --
                error: Unexpected token '=='
                == x
                ^^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_closing_paren_is_missing() {
        reject(
            "(x == y",
            expect![[r#"
                -- errors --
                error: Unmatched '('
                (x == y
                ^
            "#]],
        );
    }

    #[test]
    fn accepts_empty_tuple_expression() {
        accept(
            "()",
            expect![[r#"
                ()
            "#]],
        );
    }

    #[test]
    fn accepts_tuple_expression() {
        accept(
            r#"(1, "two", [3])"#,
            expect![[r#"
                (1, "two", [3])
            "#]],
        );
    }

    #[test]
    fn accepts_one_tuple_expression() {
        accept(
            "(x,)",
            expect![[r#"
                (x,)
            "#]],
        );
    }

    #[test]
    fn accepts_tuple_expression_with_trailing_comma() {
        accept(
            "(x, y,)",
            expect![[r#"
                (x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_nested_tuple_expression() {
        accept(
            "((a, b), (c,), ())",
            expect![[r#"
                ((a, b), (c,), ())
            "#]],
        );
    }

    #[test]
    fn accepts_parenthesized_expr_as_grouping_not_tuple() {
        accept(
            "(x)",
            expect![[r#"
                x
            "#]],
        );
    }

    #[test]
    fn accepts_tuple_expression_as_match_subject() {
        accept(
            "match (a, b) { (true, _) => 0, (false, _) => 1 }",
            expect![[r#"
                match (a, b) {
                  (true, _) => 0,
                  (false, _) => 1,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_tuple_element() {
        accept(
            "(user, 1).name",
            expect![[r#"
                (user, 1).name
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_expression_with_missing_element() {
        reject(
            "(a, , b)",
            expect![[r#"
                -- errors --
                error: Unexpected token ','
                (a, , b)
                    ^
                -- ast --
                (a, b)
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_right_operand_is_invalid() {
        reject(
            "x == )",
            expect![[r#"
                -- errors --
                error: Unexpected token ')'
                x == )
                     ^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_starting_with_dot() {
        reject(
            ".field",
            expect![[r#"
                -- errors --
                error: Unexpected token '.'
                .field
                ^
            "#]],
        );
    }

    #[test]
    fn accepts_range() {
        accept(
            "first..last",
            expect![[r#"
            range(first, last)
        "#]],
        );
    }

    #[test]
    fn accepts_inclusive_range() {
        accept(
            "1..=n",
            expect![[r#"
            range_inclusive(1, n)
        "#]],
        );
    }

    #[test]
    fn accepts_range_that_binds_looser_than_other_operators() {
        accept(
            "a + 1..b || c",
            expect![[r#"
                range(add(a, 1), or(b, c))
            "#]],
        );
    }

    #[test]
    fn accepts_range_of_method_calls() {
        accept(
            "0..items.len()",
            expect![[r#"
            range(0, items.len())
        "#]],
        );
    }

    #[test]
    fn rejects_chained_ranges() {
        reject(
            "0..1..2",
            expect![[r#"
            -- errors --
            error: Ranges cannot be chained: parenthesize one of them
            0..1..2
            ^^^^^^^
            -- ast --
            range(range(0, 1), 2)
        "#]],
        );
    }

    #[test]
    fn rejects_range_without_end() {
        reject(
            "0..",
            expect![[r#"
            -- errors --
            error: Unexpected end of expression
            0..
               ^
        "#]],
        );
    }

    #[test]
    fn rejects_expr_when_ending_with_operator() {
        reject(
            "x ==",
            expect![[r#"
                -- errors --
                error: Unexpected end of expression
                x ==
                    ^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_not_operator_has_no_operand() {
        reject(
            "!",
            expect![[r#"
                -- errors --
                error: Unexpected end of expression
                !
                 ^
            "#]],
        );
    }

    #[test]
    fn rejects_expr_when_not_operator_is_trailing() {
        reject(
            "x !",
            expect![[r#"
                -- errors --
                error: Expected token '(' but got end of file
                x !
                   ^
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_equality_operators() {
        accept(
            "a == b == c",
            expect![[r#"
                eq(eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_comparing_field_accesses() {
        accept(
            "user.name == admin.name",
            expect![[r#"
                eq(user.name, admin.name)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_less_than_or_equal_operator() {
        accept(
            "x <= y",
            expect![[r#"
                lt_eq(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_less_than_or_equal_operators() {
        accept(
            "a <= b <= c",
            expect![[r#"
                lt_eq(lt_eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_greater_than_or_equal_operator() {
        accept(
            "x >= y",
            expect![[r#"
                gt_eq(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_greater_than_or_equal_operators() {
        accept(
            "a >= b >= c",
            expect![[r#"
                gt_eq(gt_eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_deeply_nested_field_access() {
        accept(
            "app.user.profile.settings.theme",
            expect![[r#"
                app.user.profile.settings.theme
            "#]],
        );
    }

    #[test]
    fn accepts_simple_method_call() {
        accept(
            "x.foo()",
            expect![[r#"
                x.foo()
            "#]],
        );
    }

    #[test]
    fn accepts_chained_method_calls() {
        accept(
            "x.foo().bar()",
            expect![[r#"
                x.foo().bar()
            "#]],
        );
    }

    #[test]
    fn accepts_triple_chained_method_calls() {
        accept(
            "x.foo().bar().baz()",
            expect![[r#"
                x.foo().bar().baz()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_with_one_argument() {
        accept(
            "x.foo(1)",
            expect![[r#"
                x.foo(1)
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_with_several_arguments() {
        accept(
            r#"x.foo(1, y, "s")"#,
            expect![[r#"
                x.foo(1, y, "s")
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_with_trailing_comma() {
        accept(
            "x.foo(1,)",
            expect![[r#"
                x.foo(1)
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_with_method_call_argument() {
        accept(
            "x.foo(y.bar(z))",
            expect![[r#"
                x.foo(y.bar(z))
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_then_method_call() {
        accept(
            "x.field.method()",
            expect![[r#"
                x.field.method()
            "#]],
        );
    }

    #[test]
    fn accepts_positional_call_arguments() {
        accept(
            "foo(1, x)",
            expect![[r#"
                foo(1, x)
            "#]],
        );
    }

    #[test]
    fn accepts_named_call_arguments() {
        accept(
            "foo(x: 1, y: bar)",
            expect![[r#"
                foo(x: 1, y: bar)
            "#]],
        );
    }

    #[test]
    fn accepts_positional_call_of_uppercase_function() {
        accept(
            "Foo(1, x)",
            expect![[r#"
                Foo(1, x)
            "#]],
        );
    }

    #[test]
    fn accepts_named_call_of_uppercase_function() {
        accept(
            "Foo(x: 1, y: bar)",
            expect![[r#"
                Foo(x: 1, y: bar)
            "#]],
        );
    }

    #[test]
    fn accepts_call_of_uppercase_function_without_arguments() {
        accept(
            "Foo()",
            expect![[r#"
                Foo()
            "#]],
        );
    }

    #[test]
    fn accepts_quoted_argument_names() {
        accept(
            r#"Foo(id: "x", "aria-label": "Save", "for": "email", "xlink:href": "/a")"#,
            expect![[r#"
                Foo(id: "x", "aria-label": "Save", "for": "email", "xlink:href": "/a")
            "#]],
        );
    }

    #[test]
    fn accepts_string_literal_as_positional_argument() {
        accept(
            r#"Foo("x", "y")"#,
            expect![[r#"
                Foo("x", "y")
            "#]],
        );
    }

    #[test]
    fn rejects_quoted_argument_name_that_is_not_an_attribute_name() {
        reject(
            r#"Foo("my label": "x")"#,
            expect![[r#"
                -- errors --
                error: Attribute name contains invalid character: ' '
                Foo("my label": "x")
                    ^^^^^^^^^^
                -- ast --
                Foo()
            "#]],
        );
    }

    #[test]
    fn rejects_empty_quoted_argument_name() {
        reject(
            r#"Foo("": "x")"#,
            expect![[r#"
                -- errors --
                error: Attribute name cannot be empty
                Foo("": "x")
                    ^^
                -- ast --
                Foo()
            "#]],
        );
    }

    #[test]
    fn rejects_quoted_argument_name_with_an_escape_sequence() {
        reject(
            r#"Foo("a\"b": "x")"#,
            expect![[r#"
                -- errors --
                error: Attribute name contains invalid character: '\'
                Foo("a\"b": "x")
                    ^^^^^^
                -- ast --
                Foo()
            "#]],
        );
    }

    #[test]
    fn accepts_spread_among_named_arguments() {
        accept(
            r#"Foo(kind: "k", ...rest, id: "x")"#,
            expect![[r#"
                Foo(kind: "k", ...rest, id: "x")
            "#]],
        );
    }

    #[test]
    fn accepts_spread_as_the_only_argument() {
        accept(
            "Foo(...rest)",
            expect![[r#"
            Foo(...rest)
        "#]],
        );
    }

    #[test]
    fn rejects_call_mixing_positional_arguments_and_spread() {
        reject(
            "Foo(1, ...rest)",
            expect![[r#"
            -- errors --
            error: Arguments must either all be named or all be positional
            Foo(1, ...rest)
                   ^^^^^^^
            -- ast --
            Foo(1)
        "#]],
        );
    }

    #[test]
    fn rejects_call_mixing_spread_and_positional_arguments() {
        reject(
            "Foo(...rest, 1)",
            expect![[r#"
            -- errors --
            error: Arguments must either all be named or all be positional
            Foo(...rest, 1)
                         ^
            -- ast --
            Foo(...rest)
        "#]],
        );
    }

    #[test]
    fn rejects_spread_argument_without_a_name() {
        reject(
            "Foo(...)",
            expect![[r#"
            -- errors --
            error: Expected identifier but got ')'
            Foo(...)
                   ^
            -- ast --
            Foo()
        "#]],
        );
    }

    #[test]
    fn rejects_call_mixing_positional_and_quoted_named_arguments() {
        reject(
            r#"Foo(1, "aria-label": "x")"#,
            expect![[r#"
                -- errors --
                error: Arguments must either all be named or all be positional
                Foo(1, "aria-label": "x")
                       ^^^^^^^^^^^^^^^^^
                -- ast --
                Foo(1)
            "#]],
        );
    }

    #[test]
    fn accepts_variable_as_positional_argument() {
        accept(
            "foo(x)",
            expect![[r#"
                foo(x)
            "#]],
        );
    }

    #[test]
    fn rejects_call_mixing_positional_and_named_arguments() {
        reject(
            "foo(1, y: 2)",
            expect![[r#"
                -- errors --
                error: Arguments must either all be named or all be positional
                foo(1, y: 2)
                       ^^^^
                -- ast --
                foo(1)
            "#]],
        );
    }

    #[test]
    fn rejects_call_mixing_named_and_positional_arguments() {
        reject(
            "foo(x: 1, 2)",
            expect![[r#"
                -- errors --
                error: Arguments must either all be named or all be positional
                foo(x: 1, 2)
                          ^
                -- ast --
                foo(x: 1)
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_then_field_access() {
        accept(
            "x.method().field",
            expect![[r#"
                x.method().field
            "#]],
        );
    }

    #[test]
    fn accepts_mixed_field_and_method_chain() {
        accept(
            "x.a.b().c.d()",
            expect![[r#"
                x.a.b().c.d()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_in_equality() {
        accept(
            "x.foo() == y.bar()",
            expect![[r#"
                eq(x.foo(), y.bar())
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_in_logical_expression() {
        accept(
            "x.valid() && y.ready()",
            expect![[r#"
                and(x.valid(), y.ready())
            "#]],
        );
    }

    #[test]
    fn rejects_method_call_with_missing_closing_paren() {
        reject(
            "x.foo(",
            expect![[r#"
                -- errors --
                error: Unmatched '('
                x.foo(
                     ^
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_empty_string_literal() {
        accept(
            r#""""#,
            expect![[r#"
                ""
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_integer_literal() {
        accept(
            "99",
            expect![[r#"
                99
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_float_literal() {
        accept(
            "3.14",
            expect![[r#"
                3.14
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_mixed_int_and_float_operands() {
        accept(
            "42 + 3.14",
            expect![[r#"
                add(42, 3.14)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_parenthesized_expression() {
        accept(
            "(x == y)",
            expect![[r#"
                eq(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_simple_field_access() {
        accept(
            "user.name",
            expect![[r#"
                user.name
            "#]],
        );
    }

    #[test]
    fn accepts_expr_comparing_string_literal_to_field() {
        accept(
            r#""guest" == user.role"#,
            expect![[r#"
                eq("guest", user.role)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_comparing_two_variables() {
        accept(
            "x == y",
            expect![[r#"
                eq(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_string_literal() {
        accept(
            r#""hello""#,
            expect![[r#"
                "hello"
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_single_variable() {
        accept(
            "x",
            expect![[r#"
                x
            "#]],
        );
    }

    #[test]
    fn accepts_expr_comparing_two_string_literals() {
        accept(
            r#""apple" == "orange""#,
            expect![[r#"
                eq("apple", "orange")
            "#]],
        );
    }

    #[test]
    fn accepts_expr_comparing_field_to_string_literal() {
        accept(
            r#"user.name == "admin""#,
            expect![[r#"
                eq(user.name, "admin")
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_string_containing_space() {
        accept(
            r#""hello world""#,
            expect![[r#"
                "hello world"
            "#]],
        );
    }

    #[test]
    fn accepts_expr_ignoring_surrounding_whitespace() {
        accept(
            "  user . name   ==   admin . name  ",
            expect![[r#"
                eq(user.name, admin.name)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_empty_array() {
        accept(
            "[]",
            expect![[r#"
                []
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_array_of_integers() {
        accept(
            "[1, 2, 3]",
            expect![[r#"
                [1, 2, 3]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_array_of_mixed_types() {
        accept(
            r#"[1, "hello", true]"#,
            expect![[r#"
                [1, "hello", true]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_nested_arrays() {
        accept(
            "[[1, 2], [3, 4]]",
            expect![[r#"
                [[1, 2], [3, 4]]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_nested_arrays_containing_expressions() {
        accept(
            "[[1 == [1 == 2], [] == []], [3, 4]]",
            expect![[r#"
                [[eq(1, [eq(1, 2)]), eq([], [])], [3, 4]]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_array_containing_variables() {
        accept(
            "[x, user.name]",
            expect![[r#"
                [x, user.name]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_multiline_array_and_trailing_comma() {
        accept(
            "[\n\t1,\n\t2,\n\t3,\n]",
            expect![[r#"
                [1, 2, 3]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_single_element_array_and_trailing_comma() {
        accept(
            "[\n\t1,\n]",
            expect![[r#"
                [1]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_array_containing_complex_expressions() {
        accept(
            "[\n\tuser.name,\n\t!user.disabled,\n]",
            expect![[r#"
                [user.name, not(user.disabled)]
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_string_concatenation() {
        accept(
            r#""hello".concat("world")"#,
            expect![[r#"
                "hello".concat("world")
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_multiple_string_concatenations() {
        accept(
            r#""hello".concat(" ").concat("world")"#,
            expect![[r#"
                "hello".concat(" ").concat("world")
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_string_concatenation_using_variables() {
        accept(
            r#"greeting.concat(" ").concat(name)"#,
            expect![[r#"
                greeting.concat(" ").concat(name)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_string_concatenation_using_field_access() {
        accept(
            r#"user.first_name.concat(" ").concat(user.last_name)"#,
            expect![[r#"
                user.first_name.concat(" ").concat(user.last_name)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_not_equals_operator() {
        accept(
            "x != y",
            expect![[r#"
                not_eq(x, y)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_not_equals_comparing_strings() {
        accept(
            r#""hello" != "world""#,
            expect![[r#"
                not_eq("hello", "world")
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_not_equals_operators() {
        accept(
            "a != b != c",
            expect![[r#"
                not_eq(not_eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_mixed_equals_and_not_equals() {
        accept(
            "a == b != c",
            expect![[r#"
                not_eq(eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_and_operator() {
        accept(
            "a && b",
            expect![[r#"
                and(a, b)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_logical_and_operators() {
        accept(
            "a && b && c",
            expect![[r#"
                and(and(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_and_having_lower_precedence_than_equality() {
        accept(
            "a && b == c",
            expect![[r#"
                and(a, eq(b, c))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_equality_having_higher_precedence_than_logical_and() {
        accept(
            "a == b && c != d",
            expect![[r#"
                and(eq(a, b), not_eq(c, d))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_and_combining_comparisons() {
        accept(
            "x > y && a <= b",
            expect![[r#"
                and(gt(x, y), lt_eq(a, b))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_and_combining_negations() {
        accept(
            "!a && !b",
            expect![[r#"
                and(not(a), not(b))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_or_operator() {
        accept(
            "a || b",
            expect![[r#"
                or(a, b)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_logical_or_operators() {
        accept(
            "a || b || c",
            expect![[r#"
                or(or(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_or_having_lower_precedence_than_equality() {
        accept(
            "a || b == c",
            expect![[r#"
                or(a, eq(b, c))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_and_having_higher_precedence_than_or() {
        accept(
            "a && b || c",
            expect![[r#"
                or(and(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_mixed_logical_operators_respecting_precedence() {
        accept(
            "a || b && c || d",
            expect![[r#"
                or(or(a, and(b, c)), d)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_operators_and_comparisons_respecting_precedence() {
        accept(
            "x > y && a || b < c",
            expect![[r#"
                or(and(gt(x, y), a), lt(b, c))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_logical_or_combining_negations() {
        accept(
            "!a || !b",
            expect![[r#"
                or(not(a), not(b))
            "#]],
        );
    }

    #[test]
    fn rejects_expr_with_chained_relational_operators() {
        reject(
            "a < b < c",
            expect![[r#"
                -- errors --
                error: Comparison operators cannot be chained: combine the comparisons with && or parenthesize one of them
                a < b < c
                ^^^^^^^^^
                -- ast --
                lt(lt(a, b), c)
            "#]],
        );
    }

    #[test]
    fn rejects_expr_with_chained_equality_operators() {
        reject(
            "a == b == c",
            expect![[r#"
                -- errors --
                error: Comparison operators cannot be chained: combine the comparisons with && or parenthesize one of them
                a == b == c
                ^^^^^^^^^^^
                -- ast --
                eq(eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn rejects_expr_with_equality_chained_to_relational_operator() {
        reject(
            "a == b < c",
            expect![[r#"
                -- errors --
                error: Comparison operators cannot be chained: combine the comparisons with && or parenthesize one of them
                a == b < c
                ^^^^^^^^^^
                -- ast --
                lt(eq(a, b), c)
            "#]],
        );
    }

    #[test]
    fn rejects_expr_with_comparisons_chained_across_addition() {
        reject(
            "a < b + 1 <= c",
            expect![[r#"
                -- errors --
                error: Comparison operators cannot be chained: combine the comparisons with && or parenthesize one of them
                a < b + 1 <= c
                ^^^^^^^^^^^^^^
                -- ast --
                lt_eq(lt(a, add(b, 1)), c)
            "#]],
        );
    }

    #[test]
    fn rejects_expr_with_chained_comparison_on_right_of_logical_and() {
        reject(
            "a && b < c < d",
            expect![[r#"
                -- errors --
                error: Comparison operators cannot be chained: combine the comparisons with && or parenthesize one of them
                a && b < c < d
                     ^^^^^^^^^
                -- ast --
                and(a, lt(lt(b, c), d))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_comparisons_combined_by_logical_and() {
        accept(
            "a < b && b < c",
            expect![[r#"
                and(lt(a, b), lt(b, c))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_parenthesized_comparison_as_comparison_operand() {
        accept(
            "(a < b) == (c != d)",
            expect![[r#"
                eq(lt(a, b), not_eq(c, d))
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_addition_having_higher_precedence_than_equality() {
        accept(
            "x + y == z",
            expect![[r#"
                eq(add(x, y), z)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_addition_and_comparison_and_logical_and() {
        accept(
            "x + y > z && enabled",
            expect![[r#"
                and(gt(add(x, y), z), enabled)
            "#]],
        );
    }

    #[test]
    fn accepts_expr_with_chained_addition_operators() {
        accept(
            "x + y + z",
            expect![[r#"
                add(add(x, y), z)
            "#]],
        );
    }

    #[test]
    fn accepts_negative_integer_literal() {
        accept(
            "-5",
            expect![[r#"
                -5
            "#]],
        );
    }

    #[test]
    fn accepts_negative_float_literal() {
        accept(
            "-3.14",
            expect![[r#"
                -3.14
            "#]],
        );
    }

    #[test]
    fn accepts_negative_variable() {
        accept(
            "-x",
            expect![[r#"
                neg(x)
            "#]],
        );
    }

    #[test]
    fn accepts_double_negative() {
        accept(
            "--5",
            expect![[r#"
                neg(-5)
            "#]],
        );
    }

    #[test]
    fn accepts_negative_parenthesized_expression() {
        accept(
            "-(a + b)",
            expect![[r#"
                neg(add(a, b))
            "#]],
        );
    }

    #[test]
    fn accepts_negative_in_addition() {
        accept(
            "x + -y",
            expect![[r#"
                add(x, neg(y))
            "#]],
        );
    }

    #[test]
    fn accepts_subtraction_of_negative() {
        accept(
            "x - -y",
            expect![[r#"
                sub(x, neg(y))
            "#]],
        );
    }

    #[test]
    fn accepts_negative_in_comparison() {
        accept(
            "-5 < x",
            expect![[r#"
                lt(-5, x)
            "#]],
        );
    }

    #[test]
    fn accepts_negative_in_array() {
        accept(
            "[-1, -2, -3]",
            expect![[r#"
                [-1, -2, -3]
            "#]],
        );
    }

    #[test]
    fn accepts_int_min_literal() {
        accept(
            "-2147483648",
            expect![[r#"
                -2147483648
            "#]],
        );
    }

    #[test]
    fn accepts_int_min_literal_with_space_after_minus() {
        accept(
            "- 2147483648",
            expect![[r#"
                -2147483648
            "#]],
        );
    }

    #[test]
    fn accepts_negation_of_int_min_literal() {
        accept(
            "--2147483648",
            expect![[r#"
                neg(-2147483648)
            "#]],
        );
    }

    #[test]
    fn accepts_parenthesized_int_min_literal_as_receiver() {
        accept(
            "(-2147483648).abs()",
            expect![[r#"
                -2147483648.abs()
            "#]],
        );
    }

    #[test]
    fn accepts_negative_float_literal_with_space_after_minus() {
        accept(
            "- 1.5",
            expect![[r#"
                -1.5
            "#]],
        );
    }

    #[test]
    fn rejects_int_min_magnitude_before_postfix() {
        reject(
            "-2147483648.abs()",
            expect![[r#"
                -- errors --
                error: Integer literal is out of range for Int (-2147483648 to 2147483647)
                -2147483648.abs()
                 ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_int_min_magnitude_without_negation() {
        reject(
            "2147483648",
            expect![[r#"
                -- errors --
                error: Integer literal is out of range for Int (-2147483648 to 2147483647)
                2147483648
                ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_negated_literal_below_int_range() {
        reject(
            "-99999999999999999999",
            expect![[r#"
            -- errors --
            error: Integer literal is out of range for Int (-2147483648 to 2147483647)
            -99999999999999999999
            ^^^^^^^^^^^^^^^^^^^^^
        "#]],
        );
    }

    #[test]
    fn rejects_int_min_magnitude_in_subtraction() {
        reject(
            "x - 2147483648",
            expect![[r#"
                -- errors --
                error: Integer literal is out of range for Int (-2147483648 to 2147483647)
                x - 2147483648
                    ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression() {
        accept(
            "Color::Red",
            expect![[r#"
                Color::Red
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_in_equality() {
        accept(
            "Color::Red == Color::Green",
            expect![[r#"
                eq(Color::Red, Color::Green)
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_in_record_field() {
        accept(
            r#"User {name: "Alice", status: Status::Active}"#,
            expect![[r#"
                User {name: "Alice", status: Status::Active}
            "#]],
        );
    }

    #[test]
    fn rejects_enum_expression_with_lowercase_variant() {
        reject(
            "Color::red",
            expect![[r#"
                -- errors --
                error: Type name must start with an uppercase letter
                Color::red
                       ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_expression_missing_variant() {
        reject(
            "Color::",
            expect![[r#"
                -- errors --
                error: Unexpected end of expression
                Color::
                       ^
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_single_field() {
        accept(
            "Outcome::Success {value: 42}",
            expect![[r#"
                Outcome::Success {value: 42}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_multiple_fields() {
        accept(
            r#"Event::Click {x: 10, y: 20}"#,
            expect![[r#"
                Event::Click {x: 10, y: 20}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_shorthand_fields() {
        accept(
            r#"Event::Click {x, y: 20}"#,
            expect![[r#"
                Event::Click {x: x, y: 20}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_string_field() {
        accept(
            r#"Outcome::Failure {message: "something went wrong"}"#,
            expect![[r#"
                Outcome::Failure {message: "something went wrong"}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_nested_expression() {
        accept(
            r#"Outcome::Success {value: x + 1}"#,
            expect![[r#"
                Outcome::Success {value: add(x, 1)}
            "#]],
        );
    }

    #[test]
    fn rejects_enum_expression_with_spread() {
        reject(
            "Outcome::Success {...other, value: 42}",
            expect![[r#"
                -- errors --
                error: Spread is not allowed in an enum expression
                Outcome::Success {...other, value: 42}
                                  ^^^
                -- ast --
                Outcome::Success {value: 42}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_trailing_comma() {
        accept(
            "Outcome::Success {value: 42,}",
            expect![[r#"
                Outcome::Success {value: 42}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_braces_single_field() {
        accept(
            "Outcome::Success {value: 42}",
            expect![[r#"
                Outcome::Success {value: 42}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_braces_multiple_fields() {
        accept(
            "Event::Click {x: 10, y: 20}",
            expect![[r#"
                Event::Click {x: 10, y: 20}
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_with_braces_containing_record_with_braces() {
        accept(
            r#"Outcome::Success {value: Inner {x: 1}}"#,
            expect![[r#"
                Outcome::Success {value: Inner {x: 1}}
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_string_literal() {
        accept(
            r#"Some("hello")"#,
            expect![[r#"
                Some("hello")
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_integer_literal() {
        accept(
            "Some(42)",
            expect![[r#"
                Some(42)
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_variable() {
        accept(
            "Some(x)",
            expect![[r#"
                Some(x)
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_expression() {
        accept(
            "Some(a + b)",
            expect![[r#"
                Some(add(a, b))
            "#]],
        );
    }

    #[test]
    fn accepts_none() {
        accept(
            "None",
            expect![[r#"
                None
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_nested_some() {
        accept(
            "Some(Some(1))",
            expect![[r#"
                Some(Some(1))
            "#]],
        );
    }

    #[test]
    fn accepts_some_with_none() {
        accept(
            "Some(None)",
            expect![[r#"
                Some(None)
            "#]],
        );
    }

    #[test]
    fn accepts_option_in_array() {
        accept(
            "[Some(1), None, Some(2)]",
            expect![[r#"
                [Some(1), None, Some(2)]
            "#]],
        );
    }

    #[test]
    fn rejects_some_without_parentheses() {
        reject(
            "Some",
            expect![[r#"
                -- errors --
                error: Expected token '(' but got end of file
                Some
                    ^
            "#]],
        );
    }

    #[test]
    fn rejects_some_with_empty_parentheses() {
        reject(
            "Some()",
            expect![[r#"
                -- errors --
                error: Unexpected token ')'
                Some()
                     ^
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_single_arm() {
        accept(
            indoc! {r#"
                match color {Color::Red => "red"}
            "#},
            expect![[r#"
                match color {
                  Color::Red => "red",
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_multiple_arms() {
        accept(
            indoc! {r#"
                match color {
                    Color::Red => "red",
                    Color::Blue => "blue",
                    Color::Green => "green",
                }
            "#},
            expect![[r#"
                match color {
                  Color::Red => "red",
                  Color::Blue => "blue",
                  Color::Green => "green",
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_trailing_comma() {
        accept(
            indoc! {r#"
                match color {
                    Color::Red => "red",
                    Color::Blue => "blue",
                }
            "#},
            expect![[r#"
                match color {
                  Color::Red => "red",
                  Color::Blue => "blue",
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_complex_body() {
        accept(
            indoc! {r#"
                match status {
                    Status::Active => user.name,
                    Status::Inactive => "unknown",
                }
            "#},
            expect![[r#"
                match status {
                  Status::Active => user.name,
                  Status::Inactive => "unknown",
                }
            "#]],
        );
    }

    #[test]
    fn accepts_nested_match_expression() {
        accept(
            indoc! {r#"
                match outer {
                    Outer::A => match inner {Inner::X => 1, Inner::Y => 2},
                    Outer::B => 3,
                }
            "#},
            expect![[r#"
                match outer {
                  Outer::A => match inner {
                    Inner::X => 1,
                    Inner::Y => 2,
                  },
                  Outer::B => 3,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_empty_match_expression() {
        accept(
            "match color {}",
            expect![[r#"
                match color {}
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_literal_patterns() {
        accept(
            r#"match x { (0, "a") => 1, (-2147483648, "b\"c") => 2, _ => 3 }"#,
            expect![[r#"
                match x {
                  (0, "a") => 1,
                  (-2147483648, "b\"c") => 2,
                  _ => 3,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_minus_without_integer_in_pattern() {
        reject(
            r#"match x { -y => 1 }"#,
            expect![[r#"
                -- errors --
                error: Unexpected token 'y'
                match x { -y => 1 }
                           ^
                -- ast --
                match x {}
            "#]],
        );
    }

    #[test]
    fn rejects_out_of_range_integer_in_pattern() {
        reject(
            r#"match x { 2147483648 => 1, _ => 0 }"#,
            expect![[r#"
                -- errors --
                error: Integer literal is out of range for Int (-2147483648 to 2147483647)
                match x { 2147483648 => 1, _ => 0 }
                          ^^^^^^^^^^
                -- ast --
                match x {
                  _ => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_enum_field_pattern() {
        accept(
            "match result { Outcome::Success{value: v} => v, Outcome::Failure{message: m} => m }",
            expect![[r#"
                match result {
                  Outcome::Success {value: v} => v,
                  Outcome::Failure {message: m} => m,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_enum_multiple_field_pattern() {
        accept(
            "match event { Event::Click{x: a, y: b} => a + b }",
            expect![[r#"
                match event {
                  Event::Click {x: a, y: b} => add(a, b),
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_mixed_enum_patterns() {
        accept(
            "match maybe { Maybe::Just{value: v} => v, Maybe::Nothing => 0 }",
            expect![[r#"
                match maybe {
                  Maybe::Just {value: v} => v,
                  Maybe::Nothing => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_nested_enum_field_pattern() {
        accept(
            "match result { Outcome::Success{data: Some(x)} => x, _ => 0 }",
            expect![[r#"
                match result {
                  Outcome::Success {data: Some(x)} => x,
                  _ => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_wildcard_field_pattern() {
        accept(
            "match result { Outcome::Success{value: _} => 1, Outcome::Failure{message: _} => 0 }",
            expect![[r#"
                match result {
                  Outcome::Success {value: _} => 1,
                  Outcome::Failure {message: _} => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_empty_braces_pattern() {
        accept(
            "match point { Point::XY{} => 0 }",
            expect![[r#"
                match point {
                  Point::XY => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_binary_expr_subject() {
        accept(
            r#"match path == "" { true => git_ref, _ => git_ref.concat(" - ").concat(path) }"#,
            expect![[r#"
                match eq(path, "") {
                  true => git_ref,
                  _ => git_ref.concat(" - ").concat(path),
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_shorthand_enum_field_pattern() {
        accept(
            "match result { Outcome::Success{value} => value, Outcome::Failure{message} => message }",
            expect![[r#"
                match result {
                  Outcome::Success {value: value} => value,
                  Outcome::Failure {message: message} => message,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_shorthand_record_field_pattern() {
        accept(
            "match user { User{name, age} => name }",
            expect![[r#"
                match user {
                  User {name: name, age: age} => name,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_mixed_shorthand_and_explicit_field_pattern() {
        accept(
            "match event { Event::Click{x, y: b} => x + b }",
            expect![[r#"
                match event {
                  Event::Click {x: x, y: b} => add(x, b),
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_tuple_pattern() {
        accept(
            "match pair { (true, x) => x, (false, _) => 0 }",
            expect![[r#"
                match pair {
                  (true, x) => x,
                  (false, _) => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_nested_tuple_pattern() {
        accept(
            "match pair { ((a, b), Some((c, _))) => a, _ => 0 }",
            expect![[r#"
                match pair {
                  ((a, b), Some((c, _))) => a,
                  _ => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_one_tuple_pattern() {
        accept(
            "match single { (x,) => x }",
            expect![[r#"
                match single {
                  (x,) => x,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_empty_tuple_pattern() {
        accept(
            "match unit { () => 0 }",
            expect![[r#"
                match unit {
                  () => 0,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_trailing_comma_in_tuple_pattern() {
        accept(
            "match pair { (a, b,) => a }",
            expect![[r#"
                match pair {
                  (a, b) => a,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_parenthesized_pattern() {
        accept(
            "match maybe { (Some(x)) => x, (_) => 0 }",
            expect![[r#"
                match maybe {
                  Some(x) => x,
                  _ => 0,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_match_when_tuple_pattern_parenthesis_is_unmatched() {
        reject(
            "match pair { (a, b => a }",
            expect![[r#"
                -- errors --
                error: Expected token ',' but got '=>'
                match pair { (a, b => a }
                                   ^^
                -- ast --
                match pair {}
            "#]],
        );
    }

    #[test]
    fn rejects_match_when_some_pattern_parenthesis_is_unmatched() {
        reject(
            "match maybe { Some(x",
            expect![[r#"
                -- errors --
                error: Unmatched '{'
                match maybe { Some(x
                            ^

                error: Unmatched '('
                match maybe { Some(x
                                  ^
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_over_array() {
        accept(
            "for item in items { item }",
            expect![[r#"
                for item in items {
                  item
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_over_array_expression() {
        accept(
            "for item in [1, 2, 3] { item }",
            expect![[r#"
                for item in [1, 2, 3] {
                  item
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_over_inclusive_range() {
        accept(
            "for i in 1..=n { i }",
            expect![[r#"
                for i in range_inclusive(1, n) {
                  i
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_with_discarded_variable() {
        accept(
            "for _ in items { x }",
            expect![[r#"
                for _ in items {
                  x
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_with_tuple_and_record_patterns() {
        accept(
            "for (a, (_, b)) in pairs key a { for Item {label: c, count} in b { c } }",
            expect![[r#"
                for (a, (_, b)) in pairs key a {
                  for Item {label: c, count: count} in b {
                    c
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_with_pattern_missing_parenthesis() {
        reject(
            "for (a, b in pairs { a }",
            expect![[r#"
                -- errors --
                error: Expected token ',' but got 'in'
                for (a, b in pairs { a }
                          ^^
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_with_let_in_body() {
        accept(
            "for item in items { let name = item.name; name }",
            expect![[r#"
                for item in items {
                  let name = item.name;
                  name
                }
            "#]],
        );
    }

    #[test]
    fn accepts_nested_for_expressions() {
        accept(
            "for row in rows { for cell in row { cell } }",
            expect![[r#"
                for row in rows {
                  for cell in row {
                    cell
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_in_match_arm() {
        accept(
            "match x { Some(items) => for item in items { item }, None => <></> }",
            expect![[r#"
                match x {
                  Some(items) => for item in items {
                    item
                  },
                  None => fragment(),
                }
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_without_in() {
        reject(
            "for item items { item }",
            expect![[r#"
                -- errors --
                error: Expected token 'in' but got 'items'
                for item items { item }
                         ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_without_opening_brace() {
        reject(
            "for item in items item",
            expect![[r#"
                -- errors --
                error: Expected token '{' but got 'item'
                for item in items item
                                  ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_with_empty_body() {
        reject(
            "for item in items {}",
            expect![[r#"
                -- errors --
                error: Unexpected token '}'
                for item in items {}
                                   ^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_without_closing_brace() {
        reject(
            "for item in items { item",
            expect![[r#"
                -- errors --
                error: Unmatched '{'
                for item in items { item
                                  ^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_with_let_and_no_tail_expression() {
        reject(
            "for item in items { let name = item.name; }",
            expect![[r#"
                -- errors --
                error: A block must end with an expression
                for item in items { let name = item.name; }
                                                        ^
            "#]],
        );
    }

    #[test]
    fn accepts_join_macro_with_no_args() {
        accept(
            "join!()",
            expect![[r#"
                join!()
            "#]],
        );
    }

    #[test]
    fn accepts_join_macro_with_single_arg() {
        accept(
            r#"join!("hello")"#,
            expect![[r#"
                join!("hello")
            "#]],
        );
    }

    #[test]
    fn accepts_join_macro_with_multiple_args() {
        accept(
            r#"join!("foo", "bar", "baz")"#,
            expect![[r#"
                join!("foo", "bar", "baz")
            "#]],
        );
    }

    #[test]
    fn accepts_unknown_macro() {
        accept(
            "unknown!(x)",
            expect![[r#"
                unknown!(x)
            "#]],
        );
    }

    #[test]
    fn accepts_a_wildcard_lambda_parameter() {
        accept(
            "|_: Int, x| x",
            expect![[r#"
                |_: Int, x| x
            "#]],
        );
    }

    #[test]
    fn accepts_lambda_parameter_patterns() {
        accept(
            "|(a, _), Item {label: b, count}: Item, _| a",
            expect![[r#"
                |(a, _), Item {label: b, count: count}: Item, _| a
            "#]],
        );
    }

    #[test]
    fn accepts_asset_macro_with_string_literal() {
        accept(
            r#"asset!("/logo.svg")"#,
            expect![[r#"
                asset!("/logo.svg")
            "#]],
        );
    }

    #[test]
    fn rejects_array_with_trailing_comma_and_missing_closing_bracket() {
        reject(
            "[1, 2,",
            expect![[r#"
                -- errors --
                error: Unmatched '['
                [1, 2,
                ^
            "#]],
        );
    }

    #[test]
    fn rejects_record_with_trailing_comma_and_missing_closing_brace() {
        reject(
            r#"User {name: "John","#,
            expect![[r#"
                -- errors --
                error: Unmatched '{'
                User {name: "John",
                     ^
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_integer_literal() {
        accept(
            "42.to_string()",
            expect![[r#"
                42.to_string()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_float_literal() {
        accept(
            "3.14.to_string()",
            expect![[r#"
                3.14.to_string()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_string_literal() {
        accept(
            r#""hello".length()"#,
            expect![[r#"
                "hello".length()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_bool_literal() {
        accept(
            "true.to_string()",
            expect![[r#"
                true.to_string()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_parenthesized_expression() {
        accept(
            "(x + y).to_string()",
            expect![[r#"
                add(x, y).to_string()
            "#]],
        );
    }

    #[test]
    fn accepts_chained_method_calls_on_parenthesized_expression() {
        accept(
            "(x.to_float() + 0.5).to_string().length()",
            expect![[r#"
                add(x.to_float(), 0.5).to_string().length()
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_parenthesized_expression() {
        accept(
            "(rec).field",
            expect![[r#"
                rec.field
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_array_expression() {
        accept(
            "[1, 2, 3].length()",
            expect![[r#"
                [1, 2, 3].length()
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_int_literal() {
        accept(
            "42.field",
            expect![[r#"
                42.field
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_string_literal() {
        accept(
            r#""hello".length"#,
            expect![[r#"
                "hello".length
            "#]],
        );
    }

    #[test]
    fn accepts_chained_field_access_on_literal() {
        accept(
            "42.foo.bar",
            expect![[r#"
                42.foo.bar
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_record_expression() {
        accept(
            r#"User {name: "John"}.name"#,
            expect![[r#"
                User {name: "John"}.name
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_record_expression() {
        accept(
            r#"User {name: "John"}.to_string()"#,
            expect![[r#"
                User {name: "John"}.to_string()
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_enum_expression() {
        accept(
            "Status::Active.value",
            expect![[r#"
                Status::Active.value
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_some() {
        accept(
            "Some(42).unwrap()",
            expect![[r#"
                Some(42).unwrap()
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_none() {
        accept(
            "None.is_none()",
            expect![[r#"
                None.is_none()
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_some() {
        accept(
            "Some(42).value",
            expect![[r#"
                Some(42).value
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_with_higher_precedence_than_addition() {
        accept(
            "1 + 2.to_string()",
            expect![[r#"
                add(1, 2.to_string())
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_with_higher_precedence_than_multiplication() {
        accept(
            "x * y.field",
            expect![[r#"
                mul(x, y.field)
            "#]],
        );
    }

    #[test]
    fn accepts_division_and_remainder_with_multiplicative_precedence() {
        accept(
            "a + b / c % d * e",
            expect![[r#"
                add(a, mul(rem(div(b, c), d), e))
            "#]],
        );
    }

    #[test]
    fn accepts_division_as_left_associative() {
        accept(
            "a / b / c",
            expect![[r#"
                div(div(a, b), c)
            "#]],
        );
    }

    #[test]
    fn accepts_remainder_of_negated_operand() {
        accept(
            "-a % b",
            expect![[r#"
                rem(neg(a), b)
            "#]],
        );
    }

    #[test]
    fn accepts_function_call_with_no_arguments() {
        accept(
            "foo()",
            expect![[r#"
                foo()
            "#]],
        );
    }

    #[test]
    fn accepts_function_call_with_single_argument() {
        accept(
            "foo(10)",
            expect![[r#"
                foo(10)
            "#]],
        );
    }

    #[test]
    fn accepts_function_call_with_multiple_arguments() {
        accept(
            "foo(1, 2, 3)",
            expect![[r#"
                foo(1, 2, 3)
            "#]],
        );
    }

    #[test]
    fn accepts_let_statements_in_block() {
        accept(
            "{ let a = 1; let b = a + 1; a + b }",
            expect![[r#"
                {
                  let a = 1;
                  let b = add(a, 1);
                  add(a, b)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_with_type_annotation() {
        accept(
            "{ let a: Int = 1; a }",
            expect![[r#"
                {
                  let a: Int = 1;
                  a
                }
            "#]],
        );
    }

    #[test]
    fn accepts_block_in_match_arm() {
        accept(
            "match x { Some(t) => { let s = t; s }, None => \"\" }",
            expect![[r#"
                match x {
                  Some(t) => {
                    let s = t;
                    s
                  },
                  None => "",
                }
            "#]],
        );
    }

    #[test]
    fn accepts_block_as_operand_and_argument() {
        accept(
            "1 + { let a = 2; a }",
            expect![[r#"
                add(1, {
                  let a = 2;
                  a
                })
            "#]],
        );
        accept(
            "f({ let a = 2; a })",
            expect![[r#"
                f({
                  let a = 2;
                  a
                })
            "#]],
        );
    }

    #[test]
    fn accepts_block_as_let_value() {
        accept(
            "{ let x = { let a = 1; a }; x }",
            expect![[r#"
                {
                  let x = {
                    let a = 1;
                    a
                  };
                  x
                }
            "#]],
        );
    }

    #[test]
    fn accepts_redundant_braces_around_expression() {
        accept(
            "{ a }",
            expect![[r#"
            a
        "#]],
        );
    }

    #[test]
    fn rejects_block_ending_in_let() {
        reject(
            "{ let a = 1; }",
            expect![[r#"
            -- errors --
            error: A block must end with an expression
            { let a = 1; }
                       ^
        "#]],
        );
    }

    #[test]
    fn rejects_block_with_semicolon_after_tail() {
        reject(
            "{ let a = 1; a; }",
            expect![[r#"
                -- errors --
                error: A block must end with an expression
                { let a = 1; a; }
                              ^
            "#]],
        );
    }

    #[test]
    fn rejects_let_outside_block() {
        reject(
            "match x { Some(t) => let s = t; s, None => \"\" }",
            expect![[r#"
                -- errors --
                error: let is only allowed inside a block: wrap the expression in braces
                match x { Some(t) => let s = t; s, None => "" }
                                     ^^^
                -- ast --
                match x {
                  None => "",
                }
            "#]],
        );
    }

    #[test]
    fn rejects_let_without_semicolon() {
        reject(
            "{ let a = 1 a }",
            expect![[r#"
            -- errors --
            error: Expected token ';' but got 'a'
            { let a = 1 a }
                        ^
        "#]],
        );
    }

    #[test]
    fn accepts_function_call_with_expression_arguments() {
        accept(
            "foo(x + 1, bar(y))",
            expect![[r#"
                foo(add(x, 1), bar(y))
            "#]],
        );
    }

    #[test]
    fn accepts_method_call_on_function_call_result() {
        accept(
            "foo(1).to_string()",
            expect![[r#"
                foo(1).to_string()
            "#]],
        );
    }

    #[test]
    fn accepts_function_call_in_binary_expression() {
        accept(
            "foo(1) + foo(2)",
            expect![[r#"
                add(foo(1), foo(2))
            "#]],
        );
    }
}
