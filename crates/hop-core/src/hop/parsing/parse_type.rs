use super::parse_helpers::{
    expect_identifier, expect_token, next_if_eq, parse_delimited, parse_delimited_list,
};
use super::tokenize_expr::{next, peek};

use super::parsed_type::{ParsedModifier, ParsedRow, ParsedType};
use super::token::LangToken;
use crate::document::{CheapString, DocumentCursor, DocumentRange};
use crate::hop::parsing::parse_error::{Emit, ErrorEmitted, OrEmit, ParseError, ParseErrorKind};
use crate::hop::parsing::token::LangTokenPair;
use crate::html::HtmlElementKind;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;

pub fn parse_type(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
) -> Result<ParsedType, ErrorEmitted> {
    if let Some(type_range) = next_if_eq(iter, comments, errors, LangToken::TypeString) {
        return Ok(ParsedType::String { range: type_range });
    }
    if let Some(type_range) = next_if_eq(iter, comments, errors, LangToken::TypeInt) {
        return Ok(ParsedType::Int { range: type_range });
    }
    if let Some(type_range) = next_if_eq(iter, comments, errors, LangToken::TypeFloat) {
        return Ok(ParsedType::Float { range: type_range });
    }
    if let Some(type_range) = next_if_eq(iter, comments, errors, LangToken::TypeBool) {
        return Ok(ParsedType::Bool { range: type_range });
    }
    if let Some(type_range) = next_if_eq(iter, comments, errors, LangToken::TypeHtml) {
        return Ok(ParsedType::Html { range: type_range });
    }
    if let Some(type_array) = next_if_eq(iter, comments, errors, LangToken::TypeArray) {
        let left_bracket = expect_token(iter, comments, errors, &LangToken::LeftBracket)?;
        let (element, brackets) = parse_delimited(
            iter,
            comments,
            errors,
            LangTokenPair::Brackets,
            &left_bracket,
            parse_type,
        )?;
        return Ok(ParsedType::Array {
            element: Box::new(element),
            range: type_array.to(brackets),
        });
    }
    if let Some(type_option) = next_if_eq(iter, comments, errors, LangToken::TypeOption) {
        let left_bracket = expect_token(iter, comments, errors, &LangToken::LeftBracket)?;
        let (element, brackets) = parse_delimited(
            iter,
            comments,
            errors,
            LangTokenPair::Brackets,
            &left_bracket,
            parse_type,
        )?;
        return Ok(ParsedType::Option {
            element: Box::new(element),
            range: type_option.to(brackets),
        });
    }
    let function = next_if_eq(iter, comments, errors, LangToken::TypeFn)
        .map(|range| (LangToken::TypeFn, None, range))
        .or_else(|| {
            next_if_eq(iter, comments, errors, LangToken::TypeRenderFn)
                .map(|range| (LangToken::TypeRenderFn, Some(ParsedModifier::Render), range))
        })
        .or_else(|| {
            next_if_eq(iter, comments, errors, LangToken::TypeMutFn)
                .map(|range| (LangToken::TypeMutFn, Some(ParsedModifier::Mut), range))
        });
    if let Some((keyword, modifier, keyword_range)) = function {
        let left_bracket = expect_token(iter, comments, errors, &LangToken::LeftBracket)?;
        let (mut parameters, brackets) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Brackets,
            &left_bracket,
            &[],
            parse_type,
        )?;
        let range = keyword_range.to(brackets);
        let Some(result) = parameters.pop() else {
            return Err(errors.emit(ParseErrorKind::FunctionTypeWithoutResult { keyword }, range));
        };
        return Ok(ParsedType::Function {
            modifier,
            parameters,
            result: Box::new(result),
            range,
        });
    }
    if let Some(type_tuple) = next_if_eq(iter, comments, errors, LangToken::TypeTuple) {
        let left_bracket = expect_token(iter, comments, errors, &LangToken::LeftBracket)?;
        let (elements, brackets) = parse_delimited_list(
            iter,
            comments,
            errors,
            LangTokenPair::Brackets,
            &left_bracket,
            &[],
            parse_type,
        )?;
        return Ok(ParsedType::Tuple {
            elements,
            range: type_tuple.to(brackets),
        });
    }
    match peek(iter) {
        Some((LangToken::Identifier(name), type_range)) => {
            next(iter, comments, errors);
            Ok(ParsedType::Named {
                name: TypeName::new(name).or_emit(errors, &type_range)?,
                range: type_range,
            })
        }
        Some((actual, actual_range)) => Err(errors.emit(
            ParseErrorKind::ExpectedTypeNameButGot { actual },
            actual_range,
        )),
        None => Err(errors.emit(
            ParseErrorKind::ExpectedTypeNameButGotEof {},
            iter.eof_range(),
        )),
    }
}

enum OmitItem {
    Row(ParsedRow),
    Name(AttributeName, DocumentRange),
}

pub fn parse_row(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
) -> Result<ParsedRow, ErrorEmitted> {
    let (name, name_range) = match peek(iter) {
        Some((LangToken::Identifier(name), name_range)) => (name, name_range),
        Some((actual, actual_range)) => {
            return Err(errors.emit(ParseErrorKind::ExpectedRowButGot { actual }, actual_range));
        }
        None => {
            return Err(errors.emit(ParseErrorKind::ExpectedRowButGotEof {}, iter.eof_range()));
        }
    };
    next(iter, comments, errors);
    match name.as_str() {
        "Params" => {
            let left_bracket = expect_token(iter, comments, errors, &LangToken::LeftBracket)?;
            let ((function, function_range), brackets) = parse_delimited(
                iter,
                comments,
                errors,
                LangTokenPair::Brackets,
                &left_bracket,
                expect_identifier,
            )?;
            Ok(ParsedRow::Params {
                function: FunctionName::new(function).or_emit(errors, &function_range)?,
                function_range,
                range: name_range.to(brackets),
            })
        }
        "Omit" => {
            let left_bracket = expect_token(iter, comments, errors, &LangToken::LeftBracket)?;
            let mut first = true;
            let mut unquoted = None;
            let (items, brackets) = parse_delimited_list(
                iter,
                comments,
                errors,
                LangTokenPair::Brackets,
                &left_bracket,
                &[],
                |iter, comments, errors| {
                    let is_first = std::mem::replace(&mut first, false);
                    match peek(iter) {
                        Some((LangToken::StringLiteral(value), range)) => {
                            next(iter, comments, errors);
                            let name = AttributeName::new(CheapString::new(
                                value.as_raw_str().to_string(),
                            ))
                            .or_emit(errors, &range)?;
                            Ok(OmitItem::Name(name, range))
                        }
                        Some((_, range)) if !is_first => {
                            let reported = errors.emit(ParseErrorKind::OmitNameNotQuoted {}, range);
                            unquoted = Some(reported);
                            Err(reported)
                        }
                        _ => parse_row(iter, comments, errors).map(OmitItem::Row),
                    }
                },
            )?;
            let range = name_range.to(brackets);
            let mut items = items.into_iter();
            let row = match items.next() {
                Some(OmitItem::Row(row)) => row,
                Some(OmitItem::Name(_, name_range)) => {
                    return Err(errors.emit(ParseErrorKind::OmitWithoutRow {}, name_range));
                }
                None => return Err(errors.emit(ParseErrorKind::OmitWithoutRow {}, range)),
            };
            let mut names = Vec::new();
            for item in items {
                match item {
                    OmitItem::Name(name, name_range) => names.push((name, name_range)),
                    OmitItem::Row(_) => unreachable!("only the first item of Omit is a row"),
                }
            }
            if names.is_empty() {
                return Err(match unquoted {
                    Some(reported) => reported,
                    None => errors.emit(ParseErrorKind::OmitWithoutNames {}, range),
                });
            }
            Ok(ParsedRow::Omit {
                row: Box::new(row),
                names,
                range,
            })
        }
        _ => match HtmlElementKind::from_params_name(name.as_str()) {
            Some(element) => Ok(ParsedRow::Element {
                element,
                range: name_range,
            }),
            None => Err(errors.emit(ParseErrorKind::UndefinedRow { name }, name_range)),
        },
    }
}
