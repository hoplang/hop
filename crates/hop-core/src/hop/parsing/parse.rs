use super::parse_expr;
use super::parse_helpers;
use super::parsed_module::{
    ParsedDeclaration, ParsedEnumDeclaration, ParsedEnumDeclarationVariant, ParsedFieldDeclaration,
    ParsedFunctionDeclaration, ParsedImplDeclaration, ParsedImportDeclaration, ParsedModule,
    ParsedPageDeclaration, ParsedRecordDeclaration, ParsedRestParam, ParsedTypeParam,
};
use super::parsed_type::{Bound, ParsedModifier, ParsedRow};
use super::tokenize_expr;
use crate::document::{CheapString, Document, DocumentCursor, DocumentRange};

use crate::hop::parsing::ParsedType;
use crate::hop::parsing::parse_error::{Emit, ErrorEmitted, OrEmit, ParseError, ParseErrorKind};
use crate::hop::parsing::parse_type::{parse_row, parse_type};
use crate::hop::parsing::parsed_module::ParsedParameter;
use crate::hop::parsing::token::LangToken;
use crate::hop::parsing::token::LangTokenPair;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::module_name::ModuleName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::collections::HashSet;

pub fn parse(document: Document, errors: &mut Vec<ParseError>) -> ParsedModule {
    let mut iter = document.cursor();
    let mut declarations = Vec::new();
    let mut comments = Vec::new();

    loop {
        let pub_range = parse_helpers::next_if_eq(&mut iter, &mut comments, errors, LangToken::Pub);
        let declaration = match tokenize_expr::next(&mut iter, &mut comments, errors) {
            Some((LangToken::Import, keyword)) => {
                parse_import_declaration(&mut iter, &mut comments, errors, keyword, pub_range)
                    .map(ParsedDeclaration::Import)
            }
            Some((LangToken::Record, keyword)) => {
                parse_record_declaration(&mut iter, &mut comments, errors, keyword, pub_range)
                    .map(ParsedDeclaration::Record)
            }
            Some((LangToken::Enum, keyword)) => {
                parse_enum_declaration(&mut iter, &mut comments, errors, keyword, pub_range)
                    .map(ParsedDeclaration::Enum)
            }
            Some((LangToken::Page, keyword)) => {
                parse_page_declaration(&mut iter, &mut comments, errors, keyword, pub_range)
                    .map(|page| ParsedDeclaration::Page(Box::new(page)))
            }
            Some((LangToken::Impl, keyword)) => {
                parse_impl_declaration(&mut iter, &mut comments, errors, keyword, pub_range)
                    .map(ParsedDeclaration::Impl)
            }
            Some((LangToken::Fn, keyword)) => parse_function_declaration(
                &mut iter,
                &mut comments,
                errors,
                None,
                keyword,
                pub_range,
                false,
            )
            .map(|function| ParsedDeclaration::Function(Box::new(function))),
            Some((
                token @ (LangToken::Mut | LangToken::State | LangToken::Test),
                modifier_range,
            )) => {
                let modifier = match token {
                    LangToken::Mut => ParsedModifier::Mut,
                    LangToken::State => ParsedModifier::State,
                    LangToken::Test => ParsedModifier::Test,
                    _ => unreachable!(),
                };
                parse_helpers::expect_token(&mut iter, &mut comments, errors, &LangToken::Fn)
                    .and_then(|keyword| {
                        parse_function_declaration(
                            &mut iter,
                            &mut comments,
                            errors,
                            Some((modifier, modifier_range)),
                            keyword,
                            pub_range,
                            false,
                        )
                    })
                    .map(|function| ParsedDeclaration::Function(Box::new(function)))
            }
            token => {
                if let Some(pub_range) = pub_range {
                    let _ = errors.emit(ParseErrorKind::UnexpectedPubKeyword {}, pub_range);
                }
                let Some((token, token_range)) = token else {
                    break;
                };
                Err(errors.emit(ParseErrorKind::UnexpectedToken { token }, token_range))
            }
        };
        match declaration {
            Ok(declaration) => declarations.push(declaration),
            Err(reported) => {
                parse_helpers::skip_to(&mut iter, reported, |_, iter| {
                    parse_helpers::at_declaration(iter)
                });
            }
        }
    }

    debug_assert!(iter.peek().is_none(), "parser stopped before end of input");

    ParsedModule::new(declarations, comments)
}

fn parse_import_declaration(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    keyword_range: DocumentRange,
    pub_range: Option<DocumentRange>,
) -> Result<ParsedImportDeclaration, ErrorEmitted> {
    if let Some(pub_range) = pub_range {
        let _ = errors.emit(ParseErrorKind::UnexpectedPubKeyword {}, pub_range);
    }
    let mut last_segment = match tokenize_expr::next(iter, comments, errors) {
        Some((LangToken::Identifier(name), segment)) => (name, segment),
        Some((_, range)) => {
            return Err(errors.emit(ParseErrorKind::ExpectedModulePath {}, range));
        }
        None => {
            return Err(errors.emit(ParseErrorKind::ExpectedModulePath {}, iter.eof_range()));
        }
    };
    let mut module_segments: Vec<CheapString> = Vec::new();
    let mut module_path: Option<DocumentRange> = None;
    while parse_helpers::next_if_eq(iter, comments, errors, LangToken::ColonColon).is_some() {
        let segment = match tokenize_expr::next(iter, comments, errors) {
            Some((LangToken::Identifier(name), segment)) => (name, segment),
            Some((_, range)) => {
                return Err(
                    errors.emit(ParseErrorKind::ExpectedIdentifierAfterColonColon {}, range)
                );
            }
            None => {
                return Err(errors.emit(
                    ParseErrorKind::ExpectedIdentifierAfterColonColon {},
                    iter.eof_range(),
                ));
            }
        };
        let (name, range) = last_segment;
        module_segments.push(name);
        module_path = Some(match module_path {
            Some(module_path) => module_path.to(range),
            None => range,
        });
        last_segment = segment;
    }
    let (name, name_range) = last_segment;
    let Some(module_path_range) = module_path else {
        return Err(errors.emit(ParseErrorKind::ImportPathTooShort {}, name_range));
    };
    Ok(ParsedImportDeclaration {
        name: FunctionName::new(name).or_emit(errors, &name_range)?,
        import_range: keyword_range.to(name_range.clone()),
        module_name: ModuleName::new(&module_segments).or_emit(errors, &module_path_range)?,
        path_range: module_path_range.to(name_range.clone()),
        name_range,
    })
}

fn parse_record_declaration(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    keyword_range: DocumentRange,
    pub_range: Option<DocumentRange>,
) -> Result<ParsedRecordDeclaration, ErrorEmitted> {
    let (name, name_range) = parse_helpers::expect_identifier(iter, comments, errors)?;
    let left_brace = parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftBrace)?;
    let (fields, braces) = parse_field_declarations(iter, comments, errors, &left_brace)?;
    Ok(ParsedRecordDeclaration {
        type_name: TypeName::new(name).or_emit(errors, &name_range)?,
        type_name_range: name_range,
        range: pub_range.clone().unwrap_or(keyword_range).to(braces),
        fields,
        pub_range,
    })
}

fn parse_enum_declaration(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    keyword_range: DocumentRange,
    pub_range: Option<DocumentRange>,
) -> Result<ParsedEnumDeclaration, ErrorEmitted> {
    let (name, name_range) = parse_helpers::expect_identifier(iter, comments, errors)?;
    let left_brace = parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftBrace)?;
    let mut seen_names = HashSet::new();
    let (variants, braces) = parse_helpers::parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Braces,
        &left_brace,
        &[],
        |iter, comments, errors| {
            let (variant_name, variant_range) =
                parse_helpers::expect_identifier(iter, comments, errors)?;
            if !seen_names.insert(variant_name.clone()) {
                return Err(errors.emit(
                    ParseErrorKind::DuplicateVariant { name: variant_name },
                    variant_range,
                ));
            }
            let fields = parse_helpers::next_if_eq(iter, comments, errors, LangToken::LeftBrace)
                .map(|left_brace| parse_field_declarations(iter, comments, errors, &left_brace))
                .transpose()?
                .map(|(fields, _)| fields);
            Ok(ParsedEnumDeclarationVariant {
                name: TypeName::new(variant_name).or_emit(errors, &variant_range)?,
                name_range: variant_range,
                fields: fields.unwrap_or_default(),
            })
        },
    )?;
    Ok(ParsedEnumDeclaration {
        type_name: TypeName::new(name).or_emit(errors, &name_range)?,
        type_name_range: name_range,
        range: pub_range.clone().unwrap_or(keyword_range).to(braces),
        variants,
        pub_range,
    })
}

fn parse_field_declarations(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    left_brace: &DocumentRange,
) -> Result<(Vec<ParsedFieldDeclaration>, DocumentRange), ErrorEmitted> {
    let mut seen_names = HashSet::new();
    parse_helpers::parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Braces,
        left_brace,
        &[],
        |iter, comments, errors| {
            let (name, name_range) = parse_helpers::expect_identifier(iter, comments, errors)?;
            parse_helpers::expect_token(iter, comments, errors, &LangToken::Colon)?;
            let field_type = parse_type(iter, comments, errors)?;
            if !seen_names.insert(name_range.to_cheap_string()) {
                return Err(errors.emit(
                    ParseErrorKind::DuplicateField {
                        name: name_range.to_cheap_string(),
                    },
                    name_range,
                ));
            }
            Ok(ParsedFieldDeclaration {
                name: FieldName::new(name).or_emit(errors, &name_range)?,
                name_range,
                field_type,
            })
        },
    )
}

fn parse_page_declaration(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    keyword_range: DocumentRange,
    pub_range: Option<DocumentRange>,
) -> Result<ParsedPageDeclaration, ErrorEmitted> {
    let header: Result<_, ErrorEmitted> = (|| {
        let name = parse_helpers::expect_identifier(iter, comments, errors)?;
        if let Some((LangToken::LeftBrace, _)) = tokenize_expr::peek(iter) {
            return Ok((name, Vec::new()));
        }
        let left_paren =
            parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftParen)?;
        let items = parse_parameters(iter, comments, errors, &left_paren)?;
        let mut params = Vec::new();
        for item in items {
            match item {
                ParameterItem::Parameter {
                    parameter,
                    optional,
                } => {
                    // A fallback written without `?` is an optional parameter
                    // all the same.
                    let marker = optional.or_else(|| {
                        parameter
                            .fallback_value
                            .as_ref()
                            .map(|value| value.range().clone())
                    });
                    if let Some(marker) = marker {
                        let _ =
                            errors.emit(ParseErrorKind::OptionalParamNotAllowedOnPage {}, marker);
                    }
                    params.push(*parameter);
                }
                ParameterItem::Rest { range, .. } => {
                    let _ = errors.emit(ParseErrorKind::RestParamNotAllowedOnPage {}, range);
                }
                ParameterItem::SelfParam { range } => {
                    let _ = errors.emit(ParseErrorKind::SelfOutsideImpl {}, range);
                }
            }
        }
        Ok((name, params))
    })();
    let left_brace = match &header {
        Ok(_) => parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftBrace),
        Err(reported) => Err(*reported),
    };
    // Synchronize at left brace
    let left_brace = match left_brace {
        Ok(left_brace) => left_brace,
        Err(reported) => {
            parse_helpers::skip_to(iter, reported, |token, iter| {
                matches!(token, LangToken::LeftBrace | LangToken::RightBrace)
                    || parse_helpers::at_declaration(iter)
            });
            match parse_helpers::next_if_eq(iter, comments, errors, LangToken::LeftBrace) {
                // Recovery succeeded
                Some(left_brace) => left_brace,
                // No member block to consume, leave the rest to the caller
                None => return Err(reported),
            }
        }
    };

    let mut head: Option<ParsedFunctionDeclaration> = None;
    let mut body: Option<ParsedFunctionDeclaration> = None;
    let mut failed_member: Option<ErrorEmitted> = None;
    let right_brace = loop {
        if let Some(right_brace) =
            parse_helpers::next_if_eq(iter, comments, errors, LangToken::RightBrace)
        {
            break right_brace;
        }
        if let Some(member_pub_range) =
            parse_helpers::next_if_eq(iter, comments, errors, LangToken::Pub)
        {
            let _ = errors.emit(ParseErrorKind::UnexpectedPubKeyword {}, member_pub_range);
        }
        let modifier = parse_helpers::next_if_eq(iter, comments, errors, LangToken::State)
            .map(|range| (ParsedModifier::State, range));
        let Some(fn_keyword) = parse_helpers::next_if_eq(iter, comments, errors, LangToken::Fn)
        else {
            let Some((_, range)) = tokenize_expr::peek(iter) else {
                return Err(errors.emit(
                    ParseErrorKind::UnmatchedToken {
                        token: LangToken::LeftBrace,
                    },
                    left_brace,
                ));
            };
            return Err(errors.emit(ParseErrorKind::ExpectedPageMember {}, range));
        };
        // A member that fails to parse has already skipped past its body,
        // so the next member can still be parsed and reported.
        let member = match parse_function_declaration(
            iter, comments, errors, modifier, fn_keyword, None, false,
        ) {
            Ok(member) => member,
            Err(reported) => {
                failed_member = Some(reported);
                continue;
            }
        };
        let member_name = member.name.to_cheap_string();
        let slot = match member.name.as_str() {
            "head" => &mut head,
            "body" => &mut body,
            _ => {
                let _ = errors.emit(
                    ParseErrorKind::UnknownPageMember { name: member_name },
                    member.name_range.clone(),
                );
                continue;
            }
        };
        let parameters_range = match (
            member.type_params.first(),
            member.params.first(),
            &member.rest_param,
        ) {
            (Some(type_param), _, _) => Some(type_param.range.clone()),
            (None, Some(param), _) => Some(param.var_name_range.clone()),
            (None, None, Some(rest)) => Some(rest.range.clone()),
            (None, None, None) => None,
        };
        if let Some(parameters_range) = parameters_range {
            let _ = errors.emit(
                ParseErrorKind::PageMemberHasParameters {
                    name: member_name.clone(),
                },
                parameters_range,
            );
        }
        if !matches!(member.return_type, ParsedType::Html { .. }) {
            let _ = errors.emit(
                ParseErrorKind::PageMemberMustReturnHtml {
                    name: member_name.clone(),
                },
                member.return_type.range().clone(),
            );
        }
        if slot.is_some() {
            let _ = errors.emit(
                ParseErrorKind::DuplicatePageMember { name: member_name },
                member.name_range,
            );
            continue;
        }
        *slot = Some(member);
    };
    let Some(body) = body else {
        return Err(match failed_member {
            Some(reported) => reported,
            None => errors.emit(ParseErrorKind::ExpectedPageBodyBlock {}, right_brace),
        });
    };
    let ((name, name_range), params) = header?;
    Ok(ParsedPageDeclaration {
        name: TypeName::new(name).or_emit(errors, &name_range)?,
        name_range,
        params,
        head,
        body,
        range: pub_range
            .clone()
            .unwrap_or_else(|| keyword_range.clone())
            .to(right_brace),
        pub_range,
    })
}

fn parse_type_parameters(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
) -> Result<Vec<ParsedTypeParam>, ErrorEmitted> {
    let Some(left_bracket) =
        parse_helpers::next_if_eq(iter, comments, errors, LangToken::LeftBracket)
    else {
        return Ok(Vec::new());
    };
    parse_helpers::parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Brackets,
        &left_bracket,
        &[],
        |iter, comments, errors| {
            let (name, range) = parse_helpers::expect_identifier(iter, comments, errors)?;
            let name = TypeName::new(name).or_emit(errors, &range)?;
            let bound = match parse_helpers::next_if_eq(iter, comments, errors, LangToken::Colon) {
                Some(_) => {
                    let (bound, bound_range) =
                        parse_helpers::expect_identifier(iter, comments, errors)?;
                    let parsed = Bound::parse(bound.as_str());
                    if parsed.is_none() {
                        let _ =
                            errors.emit(ParseErrorKind::UnknownBound { name: bound }, bound_range);
                    }
                    parsed
                }
                None => None,
            };
            Ok(ParsedTypeParam { name, range, bound })
        },
    )
    .map(|(type_params, _)| type_params)
}

fn parse_impl_declaration(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    keyword_range: DocumentRange,
    pub_range: Option<DocumentRange>,
) -> Result<ParsedImplDeclaration, ErrorEmitted> {
    if let Some(pub_range) = pub_range {
        let _ = errors.emit(ParseErrorKind::UnexpectedPubKeyword {}, pub_range);
    }
    let type_params = parse_type_parameters(iter, comments, errors);
    let target = match &type_params {
        Ok(_) => parse_type(iter, comments, errors),
        Err(reported) => Err(*reported),
    };
    let left_brace = match &target {
        Ok(_) => parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftBrace),
        Err(reported) => Err(*reported),
    };
    let left_brace = match left_brace {
        Ok(left_brace) => left_brace,
        Err(reported) => {
            parse_helpers::skip_to(iter, reported, |token, iter| {
                matches!(token, LangToken::LeftBrace | LangToken::RightBrace)
                    || parse_helpers::at_declaration(iter)
            });
            match parse_helpers::next_if_eq(iter, comments, errors, LangToken::LeftBrace) {
                Some(left_brace) => left_brace,
                None => return Err(reported),
            }
        }
    };

    let mut functions = Vec::new();
    let right_brace = loop {
        if let Some(right_brace) =
            parse_helpers::next_if_eq(iter, comments, errors, LangToken::RightBrace)
        {
            break right_brace;
        }
        let member_pub_range = parse_helpers::next_if_eq(iter, comments, errors, LangToken::Pub);
        let modifier = parse_helpers::next_if_map(iter, comments, errors, |token| match token {
            LangToken::Mut => Some(ParsedModifier::Mut),
            LangToken::State => Some(ParsedModifier::State),
            LangToken::Test => Some(ParsedModifier::Test),
            _ => None,
        });
        let Some(fn_keyword) = parse_helpers::next_if_eq(iter, comments, errors, LangToken::Fn)
        else {
            let Some((_, range)) = tokenize_expr::peek(iter) else {
                return Err(errors.emit(
                    ParseErrorKind::UnmatchedToken {
                        token: LangToken::LeftBrace,
                    },
                    left_brace,
                ));
            };
            return Err(errors.emit(ParseErrorKind::ExpectedImplMember {}, range));
        };
        let Ok(function) = parse_function_declaration(
            iter,
            comments,
            errors,
            modifier,
            fn_keyword,
            member_pub_range,
            true,
        ) else {
            continue;
        };
        if let Some((ParsedModifier::Test, modifier_range)) = &function.modifier {
            let _ = errors.emit(
                ParseErrorKind::TestFunctionInImpl {},
                modifier_range.clone(),
            );
            continue;
        }
        if function
            .name
            .as_str()
            .starts_with(|c: char| c.is_ascii_uppercase())
        {
            let _ = errors.emit(
                ParseErrorKind::AssociatedFunctionNotSnakeCase {
                    name: function.name.to_cheap_string(),
                },
                function.name_range,
            );
            continue;
        }
        if let Some(rest) = &function.rest_param {
            let _ = errors.emit(
                ParseErrorKind::RestParamNotAllowedInImpl {},
                rest.range.clone(),
            );
            continue;
        }
        functions.push(function);
    };
    Ok(ParsedImplDeclaration {
        type_params: type_params?,
        target: target?,
        functions,
        range: keyword_range.to(right_brace),
    })
}

fn parse_function_declaration(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    modifier: Option<(ParsedModifier, DocumentRange)>,
    keyword_range: DocumentRange,
    pub_range: Option<DocumentRange>,
    receiver_allowed: bool,
) -> Result<ParsedFunctionDeclaration, ErrorEmitted> {
    let name = parse_helpers::expect_identifier(iter, comments, errors);
    let signature: Result<_, ErrorEmitted> = (|| {
        let (name, name_range) = name.as_ref().map_err(|reported| *reported)?;
        let type_params = parse_type_parameters(iter, comments, errors)?;
        let left_paren =
            parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftParen)?;
        let items = parse_parameters(iter, comments, errors, &left_paren)?;
        let (params, rest_param, receiver) =
            build_function_parameters(items, receiver_allowed, errors);
        if let Some((LangToken::LeftBrace, _)) = tokenize_expr::peek(iter) {
            return Err(errors.emit(
                ParseErrorKind::FunctionMissingReturnTypeAnnotation { name: name.clone() },
                name_range.clone(),
            ));
        }
        parse_helpers::expect_token(iter, comments, errors, &LangToken::Arrow)?;
        let return_type = parse_type(iter, comments, errors)?;
        Ok((type_params, params, rest_param, receiver, return_type))
    })();
    let has_body = signature.is_err()
        || !(parse_helpers::at_declaration(iter)
            || matches!(
                tokenize_expr::peek(iter),
                None | Some((LangToken::RightBrace, _))
            ));
    let body = match has_body {
        false => None,
        true => {
            let left_brace = match &signature {
                Ok(_) => parse_helpers::expect_token(iter, comments, errors, &LangToken::LeftBrace),
                Err(reported) => Err(*reported),
            };
            // Synchronize at left brace
            let left_brace = match left_brace {
                Ok(left_brace) => left_brace,
                Err(reported) => {
                    parse_helpers::skip_to(iter, reported, |token, iter| {
                        matches!(token, LangToken::LeftBrace | LangToken::RightBrace)
                            || parse_helpers::at_declaration(iter)
                    });
                    match parse_helpers::next_if_eq(iter, comments, errors, LangToken::LeftBrace) {
                        // Recovery succeeded
                        Some(left_brace) => left_brace,
                        // No body to consume, leave the rest to the caller
                        None => return Err(reported),
                    }
                }
            };
            // Provide a dedicated error message for empty bodies.
            if parse_helpers::next_if_eq(iter, comments, errors, LangToken::RightBrace).is_some() {
                return Err(match &name {
                    Ok((name, name_range)) => errors.emit(
                        ParseErrorKind::EmptyFunctionBody { name: name.clone() },
                        name_range.clone(),
                    ),
                    Err(reported) => *reported,
                });
            }
            Some(parse_expr::parse_block(
                iter,
                comments,
                errors,
                &left_brace,
            )?)
        }
    };
    let (name, name_range) = name?;
    let (type_params, params, rest_param, receiver, return_type) = signature?;
    let end = body
        .as_ref()
        .map_or_else(|| return_type.range().clone(), |body| body.range.clone());
    Ok(ParsedFunctionDeclaration {
        name: FunctionName::new(name).or_emit(errors, &name_range)?,
        name_range,
        type_params,
        receiver,
        params,
        rest_param,
        return_type,
        range: pub_range
            .clone()
            .or(modifier.as_ref().map(|(_, range)| range.clone()))
            .unwrap_or_else(|| keyword_range.clone())
            .to(end),
        modifier,
        body,
        pub_range,
    })
}

fn build_function_parameters(
    items: Vec<ParameterItem>,
    receiver_allowed: bool,
    errors: &mut Vec<ParseError>,
) -> (
    Vec<ParsedParameter>,
    Option<ParsedRestParam>,
    Option<DocumentRange>,
) {
    let mut params = Vec::new();
    let mut rest_param: Option<ParsedRestParam> = None;
    let mut receiver = None;
    let count = items.len();
    for (index, item) in items.into_iter().enumerate() {
        match item {
            ParameterItem::SelfParam { range } => {
                if !receiver_allowed {
                    let _ = errors.emit(ParseErrorKind::SelfOutsideImpl {}, range);
                } else if index != 0 {
                    let _ = errors.emit(ParseErrorKind::SelfMustBeFirst {}, range);
                } else {
                    receiver = Some(range);
                }
            }
            ParameterItem::Parameter {
                parameter,
                optional,
            } => {
                match (optional, &parameter.fallback_value) {
                    (Some(optional), None) => {
                        let _ = errors.emit(
                            ParseErrorKind::OptionalParamWithoutFallback {
                                name: parameter.var_name.clone(),
                            },
                            optional,
                        );
                    }
                    (None, Some(_)) => {
                        let _ = errors.emit(
                            ParseErrorKind::FallbackOnRequiredParam {
                                name: parameter.var_name.clone(),
                            },
                            parameter.var_name_range.clone(),
                        );
                    }
                    _ => {}
                }
                params.push(*parameter);
            }
            ParameterItem::Rest {
                var_name,
                range,
                row,
            } => {
                if index + 1 != count {
                    let _ = errors.emit(ParseErrorKind::RestParamMustBeLast {}, range.clone());
                }
                match rest_param {
                    Some(_) => {
                        let _ = errors.emit(ParseErrorKind::DuplicateRestParam {}, range);
                    }
                    None => {
                        rest_param = Some(ParsedRestParam {
                            name: var_name,
                            range,
                            row,
                        });
                    }
                }
            }
        }
    }
    (params, rest_param, receiver)
}

/// An item in a parameter list as written. Every declaration's parameter
/// list is parsed the same way; the declaration then rejects the items it
/// does not take.
enum ParameterItem {
    Parameter {
        parameter: Box<ParsedParameter>,
        /// The range of `name?`, when the parameter is written optional.
        optional: Option<DocumentRange>,
    },
    SelfParam {
        range: DocumentRange,
    },
    /// A `...name: Row` rest parameter.
    Rest {
        var_name: VarName,
        range: DocumentRange,
        row: ParsedRow,
    },
}

/// Parse a parameter list from a `(` the caller has already consumed,
/// through the `)` that closes it.
fn parse_parameters(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    left_paren: &DocumentRange,
) -> Result<Vec<ParameterItem>, ErrorEmitted> {
    parse_helpers::parse_delimited_list(
        iter,
        comments,
        errors,
        LangTokenPair::Parens,
        left_paren,
        &[LangToken::LeftBrace, LangToken::Arrow],
        |iter, comments, errors| {
            if let Some(range) =
                parse_helpers::next_if_eq(iter, comments, errors, LangToken::SelfValue)
            {
                return Ok(ParameterItem::SelfParam { range });
            }
            if let Some(dots_range) =
                parse_helpers::next_if_eq(iter, comments, errors, LangToken::DotDotDot)
            {
                let (var_name, var_name_range) =
                    parse_helpers::expect_identifier(iter, comments, errors)?;
                let var_name = VarName::new(var_name).or_emit(errors, &var_name_range)?;
                parse_helpers::expect_token(iter, comments, errors, &LangToken::Colon)?;
                let row = parse_row(iter, comments, errors)?;
                return Ok(ParameterItem::Rest {
                    var_name,
                    range: dots_range.to(var_name_range),
                    row,
                });
            }
            let (var_name, var_name_range) =
                parse_helpers::expect_identifier(iter, comments, errors)?;
            let optional = parse_helpers::next_if_eq(iter, comments, errors, LangToken::Question)
                .map(|question| var_name_range.clone().to(question));
            parse_helpers::expect_token(iter, comments, errors, &LangToken::Colon)?;
            let var_type = parse_type(iter, comments, errors)?;
            let fallback_value =
                if parse_helpers::next_if_eq(iter, comments, errors, LangToken::Assign).is_some() {
                    Some(parse_expr::parse_expr(iter, comments, errors)?)
                } else {
                    None
                };
            Ok(ParameterItem::Parameter {
                parameter: Box::new(ParsedParameter {
                    var_name: VarName::new(var_name).or_emit(errors, &var_name_range)?,
                    var_name_range,
                    var_type,
                    fallback_value,
                }),
                optional,
            })
        },
    )
    .map(|(items, _)| items)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::document_annotator::DocumentAnnotator;
    use crate::document_id::DocumentId;
    use crate::hop::parsing::source_generator;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    #[test]
    fn fuzz_generated_sources_parse() {
        arbtest::arbtest(|u| {
            let source = source_generator::random_source(u)?;
            let mut errors = Vec::new();
            let document_id = DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap());
            let document = Document::new(document_id, source.clone());
            parse(document, &mut errors);
            if !errors.is_empty() {
                let rendered = DocumentAnnotator::new()
                    .with_severity_label()
                    .with_lines_before(1)
                    .annotate(errors.iter().map(|e| e.to_diagnostic()))
                    .render();
                panic!("expected no parse errors, got:\n{rendered}\nsource:\n{source}");
            }
            Ok(())
        });
    }

    #[test]
    #[ignore = "needs tree-sitter"]
    fn fuzz_tree_sitter_grammar_accepts_generated_sources() {
        let workspace = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let grammar_dir = workspace.join("tree-sitter-hop");

        let generate = std::process::Command::new("tree-sitter")
            .arg("generate")
            .current_dir(&grammar_dir)
            .output()
            .expect("`tree-sitter` must be on PATH");
        assert!(
            generate.status.success(),
            "tree-sitter generate failed:\n{}{}",
            String::from_utf8_lossy(&generate.stdout),
            String::from_utf8_lossy(&generate.stderr),
        );
        let sample_dir = tempfile::TempDir::new().unwrap();
        let sample = sample_dir.path().join("sample.hop");

        arbtest::arbtest(|u| {
            let source = source_generator::random_source(u)?;
            std::fs::write(&sample, &source).unwrap();
            let output = std::process::Command::new("tree-sitter")
                .arg("parse")
                .arg("--quiet")
                .arg(&sample)
                .current_dir(&grammar_dir)
                .output()
                .expect("`tree-sitter` must be on PATH");
            if !output.status.success() {
                panic!(
                    "tree-sitter failed:\n{}{}\nsource:\n{source}",
                    String::from_utf8_lossy(&output.stdout),
                    String::from_utf8_lossy(&output.stderr),
                );
            }
            Ok(())
        });
    }

    fn accept(input: &str, expected: Expect) {
        let mut errors = Vec::new();
        let document_id = DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap());
        let document = Document::new(document_id, input.to_string());
        let module = parse(document, &mut errors);
        if !errors.is_empty() {
            let rendered = DocumentAnnotator::new()
                .with_severity_label()
                .with_lines_before(1)
                .annotate(errors.iter().map(|e| e.to_diagnostic()))
                .render();
            panic!("expected no parse errors, got:\n{rendered}");
        }
        expected.assert_eq(&module.to_string());
    }

    fn reject(input: &str, expected: Expect) {
        let mut errors = Vec::new();
        let document_id = DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap());
        let document = Document::new(document_id, input.to_string());
        let module = parse(document, &mut errors);
        if errors.is_empty() {
            panic!("expected parse errors but got none");
        }
        let rendered = DocumentAnnotator::new()
            .with_severity_label()
            .with_lines_before(1)
            .annotate(errors.iter().map(|e| e.to_diagnostic()))
            .render();
        let actual = format!("-- errors --\n{rendered}-- ast --\n{module}");
        expected.assert_eq(&actual);
    }

    #[test]
    fn accepts_empty_file() {
        accept("", expect![[""]]);
    }

    #[test]
    fn rejects_function_without_return_type_and_body() {
        reject(
            indoc! {r#"
              fn f() {
              }
            "#},
            expect![[r#"
                -- errors --
                error: Function 'f' is missing a return type annotation
                1 | fn f() {
                  |    ^

                error: Function 'f' has an empty body: a function body must be a single expression
                1 | fn f() {
                  |    ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_as_match_subject() {
        accept(
            indoc! {r#"
              fn f() -> Int {
                match Color::Red {
                  Color::Red => 1,
                }
              }
            "#},
            expect![[r#"
                fn f() -> Int {
                  match Color::Red {
                    Color::Red => 1,
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_enum_expression_as_for_source() {
        accept(
            indoc! {r#"
              fn f() -> Int {
                for x in Color::Red {
                  x
                }
              }
            "#},
            expect![[r#"
                fn f() -> Int {
                  for x in Color::Red {
                    x
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_braced_enum_expression_as_match_subject() {
        reject(
            indoc! {r#"
              fn f() -> Int {
                match Point::XY { x: 1, y: 2 } {
                  _ => 1,
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: A record or enum expression is not allowed here: surround it with parentheses
                1 | fn f() -> Int {
                2 |   match Point::XY { x: 1, y: 2 } {
                  |         ^^^^^^^^^^^^^^^^^^^^^^^^
                -- ast --
                fn f() -> Int {
                  match Point::XY {x: 1, y: 2} {
                    _ => 1,
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_with_spread_as_for_source() {
        reject(
            indoc! {r#"
              fn f(p: Point) -> Int {
                for x in Point { ...p } {
                  x
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: A record or enum expression is not allowed here: surround it with parentheses
                1 | fn f(p: Point) -> Int {
                2 |   for x in Point { ...p } {
                  |            ^^^^^^^^^^^^^^
                -- ast --
                fn f(p: Point) -> Int {
                  for x in Point {...p} {
                    x
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_expression_before_postfix_in_match_subject() {
        reject(
            indoc! {r#"
              fn f() -> Int {
                match Point { x: 1 }.x {
                  _ => 1,
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: A record or enum expression is not allowed here: surround it with parentheses
                1 | fn f() -> Int {
                2 |   match Point { x: 1 }.x {
                  |         ^^^^^^^^^^^^^^
                -- ast --
                fn f() -> Int {
                  match Point {x: 1}.x {
                    _ => 1,
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_each_record_expression_in_for_range_bounds() {
        reject(
            indoc! {"
                fn f() -> Int {
                  for x in Point { x: 1 }.x..=Point { x: 2 }.x { 1 }
                }
            "},
            expect![[r#"
                -- errors --
                error: A record or enum expression is not allowed here: surround it with parentheses
                1 | fn f() -> Int {
                2 |   for x in Point { x: 1 }.x..=Point { x: 2 }.x { 1 }
                  |            ^^^^^^^^^^^^^^

                error: A record or enum expression is not allowed here: surround it with parentheses
                1 | fn f() -> Int {
                2 |   for x in Point { x: 1 }.x..=Point { x: 2 }.x { 1 }
                  |                               ^^^^^^^^^^^^^^
                -- ast --
                fn f() -> Int {
                  for x in range_inclusive(Point {x: 1}.x, Point {x: 2}.x) {
                    1
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_parenthesized_record_expression_as_match_subject() {
        accept(
            indoc! {r#"
              fn f() -> Int {
                match (Point { x: 1 }) {
                  _ => 1,
                }
              }
            "#},
            expect![[r#"
                fn f() -> Int {
                  match Point {x: 1} {
                    _ => 1,
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_expression_inside_call_in_match_subject() {
        accept(
            indoc! {r#"
              fn f() -> Int {
                match g(Point { x: 1 }, [Color::Red { a: 1 }]) {
                  _ => 1,
                }
              }
            "#},
            expect![[r#"
                fn f() -> Int {
                  match g(Point {x: 1}, [Color::Red {a: 1}]) {
                    _ => 1,
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_bare_type_name_as_match_subject() {
        reject(
            indoc! {r#"
                fn f() -> Int {
                  match Point {
                    Point => 1,
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: A record or enum expression is not allowed here: surround it with parentheses
                1 | fn f() -> Int {
                2 |   match Point {
                  |         ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_unexpected_token_inside_nested_record_expressions() {
        reject(
            "fn f() -> Int { A { a: B { a: C { a: D { a: ] } } } } }",
            expect![[r#"
                -- errors --
                error: Unexpected token ']'
                1 | fn f() -> Int { A { a: B { a: C { a: D { a: ] } } } } }
                  |                                             ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_pub_on_record() {
        accept(
            indoc! {"
                pub record User {
                  name: String,
                }
            "},
            expect![[r#"
                pub record User {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_pub_on_enum() {
        accept(
            indoc! {"
                pub enum Status {
                  Active,
                  Inactive,
                }
            "},
            expect![[r#"
                pub enum Status {
                  Active,
                  Inactive,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_children_round_trip() {
        accept(
            indoc! {"
                fn Card(children: Html) -> Html {
                  <div>{children}</div>
                }
            "},
            expect![[r#"
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(children),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_in_function_body() {
        accept(
            indoc! {"
                fn Greeting(first: String, last: String) -> Html {
                  let name = first.concat(\" \").concat(last);
                  <h1>{name}</h1>
                }
            "},
            expect![[r#"
                fn Greeting(first: String, last: String) -> Html {
                  let name = first.concat(" ").concat(last);
                  element(
                    tag: "h1",
                    attrs: [],
                    children: [
                      interpolate(name),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_in_interpolation_and_attribute() {
        accept(
            indoc! {"
                fn Main(a: Int) -> Html {
                  <div class={ let base = \"btn\"; base }>{ let b = a + 1; b }</div>
                }
            "},
            expect![[r#"
                fn Main(a: Int) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: {
                        let base = "btn";
                        base
                      },
                    ],
                    children: [
                      interpolate({
                        let b = add(a, 1);
                        b
                      }),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_as_match_subject() {
        accept(
            indoc! {"
                fn Main(a: Int) -> Html {
                  match { let n = a; n == 1 } {
                    true => {
                      match { let m = a; m == 1 } {
                        true => <>one</>,
                        false => <></>,
                      }
                    },
                    false => <></>,
                  }
                }
            "},
            expect![[r#"
                fn Main(a: Int) -> Html {
                  match {
                    let n = a;
                    eq(n, 1)
                  } {
                    true => match {
                      let m = a;
                      eq(m, 1)
                    } {
                      true => fragment(
                        text("one"),
                      ),
                      false => fragment(),
                    },
                    false => fragment(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_function_body_ending_in_let() {
        reject(
            indoc! {"
                fn Main() -> Int {
                  let a = 1;
                }
            "},
            expect![[r#"
                -- errors --
                error: A block must end with an expression
                1 | fn Main() -> Int {
                2 |   let a = 1;
                  |            ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_pub_on_function() {
        accept(
            indoc! {"
                pub fn Button(label: String) -> Html {
                  <button>{label}</button>
                }
            "},
            expect![[r#"
                pub fn Button(label: String) -> Html {
                  element(
                    tag: "button",
                    attrs: [],
                    children: [
                      interpolate(label),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_pub_on_page() {
        accept(
            indoc! {"
                pub page Home() {
                  fn body() -> Html {
                    <div>hi</div>
                  }
                }
            "},
            expect![[r#"
                pub page Home() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("hi"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_pub_on_import() {
        reject(
            indoc! {"
                pub import other::Foo

                fn Main() -> Html {
                  <Foo/>
                }
            "},
            expect![[r#"
                -- errors --
                error: 'pub' is not allowed here
                1 | pub import other::Foo
                  | ^^^
                -- ast --
                import other::Foo

                fn Main() -> Html {
                  Foo(
                    attrs: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_pub_at_end_of_file() {
        reject(
            "pub",
            expect![[r#"
                -- errors --
                error: 'pub' is not allowed here
                1 | pub
                  | ^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_comment_between_functions() {
        accept(
            indoc! {"
                fn First() -> Html {<></>}
                // This is a comment
                fn Second() -> Html {<></>}
            "},
            expect![[r#"
                fn First() -> Html {
                  fragment()
                }

                fn Second() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_lexer_error_at_end_of_file() {
        reject(
            indoc! {"
                record A {}
                // trailing
                #
            "},
            expect![[r#"
                -- errors --
                error: Unexpected character: '#'
                2 | // trailing
                3 | #
                  | ^
                -- ast --
                record A {}
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_string_at_end_of_file() {
        reject(
            indoc! {"
                record A {}
                \"abc
            "},
            expect![[r#"
                -- errors --
                error: Unterminated string literal
                1 | record A {}
                2 | "abc
                  | ^^^^
                -- ast --
                record A {}
            "#]],
        );
    }

    #[test]
    fn accepts_keyword_function_syntax() {
        accept(
            indoc! {"
                fn Foo() -> Html {
                  <div>hello</div>
                }
            "},
            expect![[r#"
                fn Foo() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("hello"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_keyword_function_with_params() {
        accept(
            indoc! {"
                fn Foo(name: String, count: Int) -> Html {
                  <div>{name}</div>
                }
            "},
            expect![[r#"
                fn Foo(name: String, count: Int) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(name),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_keyword_function_with_trailing_comment() {
        accept(
            indoc! {r#"
                fn Button(
                  // The button label
                  label: String,
                  // Whether the button is disabled
                  disabled?: Bool = false,
                  // More params to come
                ) -> Html {
                  <>{label}</>
                }
            "#},
            expect![[r#"
                fn Button(label: String, disabled?: Bool = false) -> Html {
                  fragment(
                    interpolate(label),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_nested_for_loops() {
        accept(
            indoc! {"
                record T {
                  t: Array[String],
                }
                record S {
                  s: T,
                }
                fn Main(i: Array[S]) -> Html {
                    <>
                        {for j in i {
                          for k in j.s.t {
                            match k {
                              true => <></>,
                              false => <></>,
                            }
                          }
                        }}
                        {for p in i {
                          for k in p.s.t {
                            for item in k { <></> }
                          }
                        }}
                    </>
                }
            "},
            expect![[r#"
                record T {
                  t: Array[String],
                }

                record S {
                  s: T,
                }

                fn Main(i: Array[S]) -> Html {
                  fragment(
                    interpolate(for j in i {
                      for k in j.s.t {
                        match k {
                          true => fragment(),
                          false => fragment(),
                        }
                      }
                    }),
                    interpolate(for p in i {
                      for k in p.s.t {
                        for item in k {
                          fragment()
                        }
                      }
                    }),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_form_with_inputs() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    <form id="form">
                        <input type="text" required/>
                        <button type="submit">Send</button>
                    </form>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "form",
                    attrs: [
                      id: "form",
                    ],
                    children: [
                      element(
                        tag: "input",
                        attrs: [
                          type: "text",
                          required,
                        ],
                      ),
                      element(
                        tag: "button",
                        attrs: [
                          type: "submit",
                        ],
                        children: [
                          text("Send"),
                        ],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_fragment_with_several_children() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    <><p>one</p><p>two</p></>
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    element(
                      tag: "p",
                      attrs: [],
                      children: [
                        text("one"),
                      ],
                    ),
                    element(
                      tag: "p",
                      attrs: [],
                      children: [
                        text("two"),
                      ],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_empty_fragment() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    <></>
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_nested_fragments() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    <><>one</>two</>
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    fragment(
                      text("one"),
                    ),
                    text("two"),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_fragment_inside_an_element() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    <div><>one</></div>
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      fragment(
                        text("one"),
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_whitespace_in_a_closing_fragment_tag() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    <>one</ >
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    text("one"),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn reads_a_fragment_in_raw_text_as_text() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <script><></script>
                }
            "},
            expect![[r#"
                -- errors --
                error: <script> elements are not allowed
                1 | fn Main() -> Html {
                2 |     <script><></script>
                  |      ^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_script_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <script>alert(1)</script>
                }
            "},
            expect![[r#"
                -- errors --
                error: <script> elements are not allowed
                1 | fn Main() -> Html {
                2 |     <script>alert(1)</script>
                  |      ^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_style_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <style>.a { color: red; }</style>
                }
            "},
            expect![[r#"
                -- errors --
                error: <style> elements are not allowed
                1 | fn Main() -> Html {
                2 |     <style>.a { color: red; }</style>
                  |      ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_template_elements() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div>
                        <template><p>A</p></template>
                        <template shadowrootmode=\"open\"><p>B</p></template>
                    </div>
                }
            "},
            expect![[r#"
                -- errors --
                error: <template> elements are not allowed
                2 |     <div>
                3 |         <template><p>A</p></template>
                  |          ^^^^^^^^

                error: <template> elements are not allowed
                3 |         <template><p>A</p></template>
                4 |         <template shadowrootmode="open"><p>B</p></template>
                  |          ^^^^^^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_base_embed_and_object_elements() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <>
                        <base href=\"/\"/>
                        <embed src=\"/a.pdf\"/>
                        <object data=\"/a.pdf\"></object>
                    </>
                }
            "},
            expect![[r#"
                -- errors --
                error: <base> elements are not allowed
                2 |     <>
                3 |         <base href="/"/>
                  |          ^^^^

                error: <embed> elements are not allowed
                3 |         <base href="/"/>
                4 |         <embed src="/a.pdf"/>
                  |          ^^^^^

                error: <object> elements are not allowed
                4 |         <embed src="/a.pdf"/>
                5 |         <object data="/a.pdf"></object>
                  |          ^^^^^^
                -- ast --
                fn Main() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_html_head_and_body_elements() {
        reject(
            indoc! {"
                page Main {
                    fn body() -> Html {
                        <html>
                            <head></head>
                            <body>Hello</body>
                        </html>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: <html> elements are not allowed
                2 |     fn body() -> Html {
                3 |         <html>
                  |          ^^^^

                error: <head> elements are not allowed
                3 |         <html>
                4 |             <head></head>
                  |              ^^^^

                error: <body> elements are not allowed
                4 |             <head></head>
                5 |             <body>Hello</body>
                  |              ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_svg_animation_elements() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <svg>
                        <animate attributeName=\"x\" to=\"1\"></animate>
                        <set attributeName=\"x\" to=\"1\"></set>
                        <mpath href=\"#p\"></mpath>
                    </svg>
                }
            "},
            expect![[r##"
                -- errors --
                error: Unknown element <animate>
                2 |     <svg>
                3 |         <animate attributeName="x" to="1"></animate>
                  |          ^^^^^^^

                error: Unknown element <set>
                3 |         <animate attributeName="x" to="1"></animate>
                4 |         <set attributeName="x" to="1"></set>
                  |          ^^^

                error: Unknown element <mpath>
                4 |         <set attributeName="x" to="1"></set>
                5 |         <mpath href="#p"></mpath>
                  |          ^^^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "svg",
                    attrs: [],
                    children: [],
                  )
                }
            "##]],
        );
    }

    #[test]
    fn rejects_empty_style_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <style></style>
                }
            "},
            expect![[r#"
                -- errors --
                error: <style> elements are not allowed
                1 | fn Main() -> Html {
                2 |     <style></style>
                  |      ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_self_closing_style_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <style />
                }
            "},
            expect![[r#"
                -- errors --
                error: <style> elements are not allowed
                1 | fn Main() -> Html {
                2 |     <style />
                  |      ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_when_tags_are_not_closed() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div>
                    <p>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <div>
                1 | fn Main() -> Html {
                2 |     <div>
                  |      ^^^

                error: Unclosed <p>
                2 |     <div>
                3 |     <p>
                  |      ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      element(
                        tag: "p",
                        attrs: [],
                        children: [],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn recovers_at_the_next_declaration_after_a_broken_one() {
        reject(
            indoc! {r#"
                record User {
                  name: String
                  age: Int,
                }
                enum Color { Red, Green }
                fn double(x: Int) -> Int { x }
                fn Card(title: String) -> Html {
                  <div>{title}</div>
                }
                page Home() {
                  fn body() -> Html {
                    <Card title="hi"/>
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: Expected token ',' but got 'age'
                 2 |   name: String
                 3 |   age: Int,
                   |   ^^^
                -- ast --
                record User {
                  name: String,
                }

                enum Color {
                  Red,
                  Green,
                }

                fn double(x: Int) -> Int {
                  x
                }

                fn Card(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(title),
                    ],
                  )
                }

                page Home() {
                  fn body() -> Html {
                    Card(
                      attrs: [
                        title: "hi",
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_broken_expression_inside_a_body() {
        reject(
            indoc! {"
                fn First() -> Html {
                  <div>{1 +}</div>
                }
                fn Second() -> Html {
                  <></>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token '}'
                1 | fn First() -> Html {
                2 |   <div>{1 +}</div>
                  |            ^
                -- ast --
                fn First() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn Second() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_a_declaration_cut_short() {
        reject(
            indoc! {"
                fn broken(x: Int
                state fn Whole() -> Html {
                  <></>
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token ')' but got 'state'
                1 | fn broken(x: Int
                2 | state fn Whole() -> Html {
                  | ^^^^^
                -- ast --
                state fn Whole() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_closing_tag_closes_an_outer_tag() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div><span></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <span>
                1 | fn Main() -> Html {
                2 |     <div><span></div>
                  |           ^^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      element(
                        tag: "span",
                        attrs: [],
                        children: [],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_closing_tag_closes_past_several_open_tags() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div><span><><b></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <span>
                1 | fn Main() -> Html {
                2 |     <div><span><><b></div>
                  |           ^^^^

                error: Unclosed <>
                1 | fn Main() -> Html {
                2 |     <div><span><><b></div>
                  |                ^^

                error: Unclosed <b>
                1 | fn Main() -> Html {
                2 |     <div><span><><b></div>
                  |                   ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      element(
                        tag: "span",
                        attrs: [],
                        children: [
                          fragment(
                            element(
                              tag: "b",
                              attrs: [],
                              children: [],
                            ),
                          ),
                        ],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_closing_tag_for_a_tag_that_was_never_opened() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div></p></></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unmatched </p>
                1 | fn Main() -> Html {
                2 |     <div></p></></div>
                  |          ^^^^

                error: Unmatched </>
                1 | fn Main() -> Html {
                2 |     <div></p></></div>
                  |              ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_closing_tag_once_the_tag_it_names_is_already_closed() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div></div></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token '/'
                1 | fn Main() -> Html {
                2 |     <div></div></div>
                  |                 ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_an_empty_body() {
        reject(
            indoc! {"
                fn Main() -> Html {
                }
            "},
            expect![[r#"
                -- errors --
                error: Function 'Main' has an empty body: a function body must be a single expression
                1 | fn Main() -> Html {
                  |    ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_several_roots_in_a_function_body() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <p>one</p>
                    <p>two</p>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token '/'
                2 |     <p>one</p>
                3 |     <p>two</p>
                  |            ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_several_roots_in_a_page_body() {
        reject(
            indoc! {"
                page Main() {
                  fn body() -> Html {
                      <p>one</p>
                      <p>two</p>
                  }
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token '/'
                3 |       <p>one</p>
                4 |       <p>two</p>
                  |              ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_several_roots_in_a_page_head_and_body() {
        reject(
            indoc! {"
                page Main {
                    fn head() -> Html {
                        <title>one</title>
                        <meta charset=\"utf-8\"/>
                    }
                    fn body() -> Html {
                        <p>one</p>
                        <p>two</p>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '}' but got 'charset'
                 3 |         <title>one</title>
                 4 |         <meta charset="utf-8"/>
                   |               ^^^^^^^

                error: Unexpected token '/'
                 7 |         <p>one</p>
                 8 |         <p>two</p>
                   |                ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_text_beside_an_expression_inside_a_fragment() {
        accept(
            indoc! {"
                fn Greeting(name: String) -> Html {
                    <>Hello, {name}!</>
                }
            "},
            expect![[r#"
                fn Greeting(name: String) -> Html {
                  fragment(
                    text("Hello, "),
                    interpolate(name),
                    text("!"),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_fragment_is_not_closed() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <>one
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <>
                1 | fn Main() -> Html {
                2 |     <>one
                  |     ^^
                -- ast --
                fn Main() -> Html {
                  fragment(
                    text("one"),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_closing_fragment_for_a_fragment_that_was_never_opened() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <div></></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unmatched </>
                1 | fn Main() -> Html {
                2 |     <div></></div>
                  |          ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_closing_fragment_closes_an_outer_tag() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <><div></>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <div>
                1 | fn Main() -> Html {
                2 |     <><div></>
                  |        ^^^
                -- ast --
                fn Main() -> Html {
                  fragment(
                    element(
                      tag: "div",
                      attrs: [],
                      children: [],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_left_angle_that_does_not_open_a_fragment() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    < >
                }
            "},
            expect![[r#"
                -- errors --
                error: Unterminated tag start
                1 | fn Main() -> Html {
                2 |     < >
                  |     ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_void_tags_with_closing_tags() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    <>
                        <hr></hr>
                        <br></br>
                        <input></input>
                    </>
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    element(
                      tag: "hr",
                      attrs: [],
                    ),
                    element(
                      tag: "br",
                      attrs: [],
                    ),
                    element(
                      tag: "input",
                      attrs: [],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unclosed_void_tag() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    <p>one<br>two</p>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <br>
                1 | fn Main() -> Html {
                2 |     <p>one<br>two</p>
                  |            ^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      text("one"),
                      element(
                        tag: "br",
                        attrs: [],
                        children: [
                          text("two"),
                        ],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_void_tags_to_be_self_closing() {
        accept(
            indoc! {r#"
                import bar::Bar
                fn Main() -> Html {
                    <>
                        <hr/>
                        <br/>
                        <input/>
                    </>
                }
                fn Foo() -> Html {
                    <></>
                }
            "#},
            expect![[r#"
                import bar::Bar

                fn Main() -> Html {
                  fragment(
                    element(
                      tag: "hr",
                      attrs: [],
                    ),
                    element(
                      tag: "br",
                      attrs: [],
                    ),
                    element(
                      tag: "input",
                      attrs: [],
                    ),
                  )
                }

                fn Foo() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unquoted_attribute_value() {
        reject(
            "fn Main() -> Html {<div class=foo></div>}",
            expect![[r#"
                -- errors --
                error: Expected quoted attribute value or expression
                1 | fn Main() -> Html {<div class=foo></div>}
                  |                         ^^^^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      foo,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_single_quoted_attribute_value() {
        reject(
            "fn Main() -> Html {<input type='number'/>}",
            expect![[r#"
                -- errors --
                error: Single-quoted attribute values are not supported: use double quotes
                1 | fn Main() -> Html {<input type='number'/>}
                  |                                ^^^^^^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "input",
                    attrs: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_escaped_double_quote_in_quoted_attribute_value() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                  <div title="say \"hi\"" class="a\\"></div>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      title: "say \\\"hi\\\"",
                      class: "a\\\\",
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_quoted_attribute_value_closed_by_escaped_double_quote() {
        reject(
            r#"fn Main() -> Html {<div title="a\"></div>}"#,
            expect![[r#"
                -- errors --
                error: Unmatched '{'
                1 | fn Main() -> Html {<div title="a\"></div>}
                  |                   ^

                error: Unterminated opening tag
                1 | fn Main() -> Html {<div title="a\"></div>}
                  |                     ^^^

                error: Unclosed <div>
                1 | fn Main() -> Html {<div title="a\"></div>}
                  |                     ^^^

                error: Unmatched "
                1 | fn Main() -> Html {<div title="a\"></div>}
                  |                               ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_invalid_markup_declaration() {
        reject(
            "fn Main() -> Html {<!foo>}",
            expect![[r#"
                -- errors --
                error: Invalid markup declaration
                1 | fn Main() -> Html {<!foo>}
                  |                    ^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_comment() {
        reject(
            "fn Main() -> Html {<!--",
            expect![[r#"
                -- errors --
                error: Unterminated comment
                1 | fn Main() -> Html {<!--
                  |                    ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_opening_tag() {
        reject(
            "fn Main() -> Html {<div <div>}",
            expect![[r#"
                -- errors --
                error: Unterminated opening tag
                1 | fn Main() -> Html {<div <div>}
                  |                     ^^^

                error: Unclosed <div>
                1 | fn Main() -> Html {<div <div>}
                  |                     ^^^

                error: Unclosed <div>
                1 | fn Main() -> Html {<div <div>}
                  |                          ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      element(
                        tag: "div",
                        attrs: [],
                        children: [],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_closing_tag() {
        reject(
            "fn Main() -> Html {<div></div }",
            expect![[r#"
                -- errors --
                error: Unclosed <div>
                1 | fn Main() -> Html {<div></div }
                  |                     ^^^

                error: Unterminated closing tag
                1 | fn Main() -> Html {<div></div }
                  |                           ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_spread_without_a_name() {
        reject(
            "fn Main() -> Html {<div ...>text</div>}",
            expect![[r#"
                -- errors --
                error: Missing variable name for spread
                1 | fn Main() -> Html {<div ...>text</div>}
                  |                         ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("text"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_tag_start() {
        reject(
            "fn Main() -> Html {< div>}",
            expect![[r#"
                -- errors --
                error: Unterminated tag start
                1 | fn Main() -> Html {< div>}
                  |                    ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_doctype_tags_inside_functions() {
        reject(
            indoc! {"
                fn Main(foo: String) -> Html {
                    <!DOCTYPE html>
                    <html>
                        <body>
                            <div>hello world</div>
                        </body>
                    </html>
                }
            "},
            expect![[r#"
                -- errors --
                error: <!doctype> declarations are not allowed: one is inserted automatically
                1 | fn Main(foo: String) -> Html {
                2 |     <!DOCTYPE html>
                  |     ^^^^^^^^^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_lowercase_doctype() {
        reject(
            "fn Main() -> Html {<!doctype html>}",
            expect![[r#"
                -- errors --
                error: <!doctype> declarations are not allowed: one is inserted automatically
                1 | fn Main() -> Html {<!doctype html>}
                  |                    ^^^^^^^^^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_mixed_case_doctype() {
        reject(
            "fn Main() -> Html {<!DocType html>}",
            expect![[r#"
                -- errors --
                error: <!doctype> declarations are not allowed: one is inserted automatically
                1 | fn Main() -> Html {<!DocType html>}
                  |                    ^^^^^^^^^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_doctype() {
        reject(
            "fn Main() -> Html {<!doctype html",
            expect![[r#"
                -- errors --
                error: Invalid markup declaration
                1 | fn Main() -> Html {<!doctype html
                  |                    ^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_partial_doctype_keyword() {
        reject(
            "fn Main() -> Html {<!doc>}",
            expect![[r#"
                -- errors --
                error: Invalid markup declaration
                1 | fn Main() -> Html {<!doc>}
                  |                    ^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_markup_declaration_with_single_dash() {
        reject(
            "fn Main() -> Html {<!-a>}",
            expect![[r#"
                -- errors --
                error: Invalid markup declaration
                1 | fn Main() -> Html {<!-a>}
                  |                    ^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_when_function_parameter_has_parse_error_in_type_name() {
        reject(
            indoc! {"
                fn Main(data: Array[) -> Html {
                    <div>{data}</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected type name but got ')'
                1 | fn Main(data: Array[) -> Html {
                  |                     ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(data),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_field_access_on_record() {
        accept(
            indoc! {r#"
                record User {
                  url: String,
                  theme: String,
                }
                fn Main(user: User) -> Html {
                    <a href={user.url} class={user.theme}>Link</a>
                }
            "#},
            expect![[r#"
                record User {
                  url: String,
                  theme: String,
                }

                fn Main(user: User) -> Html {
                  element(
                    tag: "a",
                    attrs: [
                      href: user.url,
                      class: user.theme,
                    ],
                    children: [
                      text("Link"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_with_invalid_type_in_declaration() {
        reject(
            indoc! {r#"
                record User {
                  url: x,
                  theme: String,
                }
            "#},
            expect![[r#"
                -- errors --
                error: Type name must start with an uppercase letter
                1 | record User {
                2 |   url: x,
                  |        ^
                -- ast --
                record User {
                  theme: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_multiple_expressions_in_attribute() {
        reject(
            indoc! {r#"
                fn Main(style1: String, style2: String, style3: String) -> Html {
                    <div class={style1, style2, style3}>Content</div>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Expected token '}' but got ','
                1 | fn Main(style1: String, style2: String, style3: String) -> Html {
                2 |     <div class={style1, style2, style3}>Content</div>
                  |                       ^
                -- ast --
                fn Main(style1: String, style2: String, style3: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("Content"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_import_has_only_one_segment() {
        reject(
            indoc! {r#"
                import Foo

                fn Main() -> Html {
                	<Foo/>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Import path must have at least two segments: module::Name
                1 | import Foo
                  |        ^^^
                -- ast --
                fn Main() -> Html {
                  Foo(
                    attrs: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_calls() {
        accept(
            indoc! {"
                fn Main(p: String) -> Html {
                    <>
                        <Foo/>
                        <Foo/>
                    </>
                }
            "},
            expect![[r#"
                fn Main(p: String) -> Html {
                  fragment(
                    Foo(
                      attrs: [],
                    ),
                    Foo(
                      attrs: [],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_calls_with_params() {
        accept(
            indoc! {r#"
                import foo::Foo
                import bar::Bar
                record Data {
                  user: String,
                }
                fn Main(data: Data) -> Html {
                    <>
                        <Foo a={data}/>
                        <Bar b={data.user}/>
                    </>
                }
            "#},
            expect![[r#"
                import foo::Foo

                import bar::Bar

                record Data {
                  user: String,
                }

                fn Main(data: Data) -> Html {
                  fragment(
                    Foo(
                      attrs: [
                        a: data,
                      ],
                    ),
                    Bar(
                      attrs: [
                        b: data.user,
                      ],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop() {
        accept(
            indoc! {"
                fn Main(item: Array[String]) -> Html {
                    for item in items { <div>Item content</div> }
                }
            "},
            expect![[r#"
                fn Main(item: Array[String]) -> Html {
                  for item in items {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Item content"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_text_expression() {
        accept(
            indoc! {"
                fn Main(foo: Array[String]) -> Html {
                    for v in foo { <div>{v}</div> }
                }
            "},
            expect![[r#"
                fn Main(foo: Array[String]) -> Html {
                  for v in foo {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(v),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_inclusive_range() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    for i in 0..=5 { <>{i}</> }
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  for i in range_inclusive(0, 5) {
                    fragment(
                      interpolate(i),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_variable_range_bounds() {
        accept(
            indoc! {"
                fn Main(start: Int, end: Int) -> Html {
                    for x in start..=end { <>{x}</> }
                }
            "},
            expect![[r#"
                fn Main(start: Int, end: Int) -> Html {
                  for x in range_inclusive(start, end) {
                    fragment(
                      interpolate(x),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_expression_range_bounds() {
        accept(
            indoc! {"
                fn Main(count: Int) -> Html {
                    for i in 1..=count + 1 { <>{i}</> }
                }
            "},
            expect![[r#"
                fn Main(count: Int) -> Html {
                  for i in range_inclusive(1, add(count, 1)) {
                    fragment(
                      interpolate(i),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_underscore_binding() {
        accept(
            indoc! {"
                fn Main(items: Array[String]) -> Html {
                    for _ in items { <>item</> }
                }
            "},
            expect![[r#"
                fn Main(items: Array[String]) -> Html {
                  for _ in items {
                    fragment(
                      text("item"),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_underscore_and_range() {
        accept(
            indoc! {"
                fn Main() -> Html {
                    for _ in 0..=5 { <>item</> }
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  for _ in range_inclusive(0, 5) {
                    fragment(
                      text("item"),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_loop_with_underscore_and_variable_range() {
        accept(
            indoc! {"
                fn Main(start: Int, end: Int) -> Html {
                    for _ in start..=end { <>item</> }
                }
            "},
            expect![[r#"
                fn Main(start: Int, end: Int) -> Html {
                  for _ in range_inclusive(start, end) {
                    fragment(
                      text("item"),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_as_function_body() {
        accept(
            indoc! {"
                fn Dots(n: Int) -> Html {
                    for _ in 1..=n {
                        <span>.</span>
                    }
                }
            "},
            expect![[r#"
                fn Dots(n: Int) -> Html {
                  for _ in range_inclusive(1, n) {
                    element(
                      tag: "span",
                      attrs: [],
                      children: [
                        text("."),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_in_interpolation() {
        accept(
            indoc! {"
                fn ItemList(items: Array[Item]) -> Html {
                    <ul>
                        {for item in items {
                            let name = item.name;
                            <li>{name}</li>
                        }}
                    </ul>
                }
            "},
            expect![[r#"
                fn ItemList(items: Array[Item]) -> Html {
                  element(
                    tag: "ul",
                    attrs: [],
                    children: [
                      interpolate(for item in items {
                        let name = item.name;
                        element(
                          tag: "li",
                          attrs: [],
                          children: [
                            interpolate(name),
                          ],
                        )
                      }),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_in_attribute() {
        accept(
            indoc! {"
                fn Main(items: Array[Item]) -> Html {
                    <Table rows={for item in items { <tr>{item.name}</tr> }}/>
                }
            "},
            expect![[r#"
                fn Main(items: Array[Item]) -> Html {
                  Table(
                    attrs: [
                      rows: for item in items {
                        element(
                          tag: "tr",
                          attrs: [],
                          children: [
                            interpolate(item.name),
                          ],
                        )
                      },
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_on_bool_with_nested_for_loop() {
        accept(
            indoc! {"
                fn Main(x: Bool, data: Array[String]) -> Html {
	                match x {
	                  true => for d in data { <>{d}</> },
	                  false => <></>,
	                }
                }
            "},
            expect![[r#"
                fn Main(x: Bool, data: Array[String]) -> Html {
                  match x {
                    true => for d in data {
                      fragment(
                        interpolate(d),
                      )
                    },
                    false => fragment(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_html_element() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                    <dvi>oops</dvi>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Unknown element <dvi>
                1 | fn Main() -> Html {
                2 |     <dvi>oops</dvi>
                  |      ^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_mathml_element() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                    <math></math>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Unknown element <math>
                1 | fn Main() -> Html {
                2 |     <math></math>
                  |      ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_custom_element() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                    <my-widget>hi</my-widget>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Unknown element <my-widget>
                1 | fn Main() -> Html {
                2 |     <my-widget>hi</my-widget>
                  |      ^^^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_complex_svg_structure() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    <div class="navbar">
                        <svg xmlns="http://www.w3.org/2000/svg" width="128" height="128" version="1.1" viewBox="0 0 128 128" class="size-12">
                            <g style="fill: none; stroke: currentcolor; stroke-width: 5px; stroke-linecap: round; stroke-linejoin: round;">
                                <path d="M20.04 38 64 22l43.96 16L64 54Z"></path>
                                <path d="M17.54 47.09v48l35.099 12.775"></path>
                                <path d="M64 112V64l46.46-16.91v48L77.988 106.91"></path>
                            </g>
                        </svg>
                        <ul>
                            <li><a href="/">Home</a></li>
                        </ul>
                    </div>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: "navbar",
                    ],
                    children: [
                      element(
                        tag: "svg",
                        attrs: [
                          xmlns: "http://www.w3.org/2000/svg",
                          width: "128",
                          height: "128",
                          version: "1.1",
                          viewBox: "0 0 128 128",
                          class: "size-12",
                        ],
                        children: [
                          element(
                            tag: "g",
                            attrs: [
                              style: "fill: none; stroke: currentcolor; stroke-width: 5px; stroke-linecap: round; stroke-linejoin: round;",
                            ],
                            children: [
                              element(
                                tag: "path",
                                attrs: [
                                  d: "M20.04 38 64 22l43.96 16L64 54Z",
                                ],
                                children: [],
                              ),
                              element(
                                tag: "path",
                                attrs: [
                                  d: "M17.54 47.09v48l35.099 12.775",
                                ],
                                children: [],
                              ),
                              element(
                                tag: "path",
                                attrs: [
                                  d: "M64 112V64l46.46-16.91v48L77.988 106.91",
                                ],
                                children: [],
                              ),
                            ],
                          ),
                        ],
                      ),
                      element(
                        tag: "ul",
                        attrs: [],
                        children: [
                          element(
                            tag: "li",
                            attrs: [],
                            children: [
                              element(
                                tag: "a",
                                attrs: [
                                  href: "/",
                                ],
                                children: [
                                  text("Home"),
                                ],
                              ),
                            ],
                          ),
                        ],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_parameter_with_string_type() {
        accept(
            indoc! {"
                fn Main(data: String) -> Html {
                    <div>{data}</div>
                }
            "},
            expect![[r#"
                fn Main(data: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(data),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_parameter_with_record_type() {
        accept(
            indoc! {"
                record Data {
                  message: String,
                }

                fn Main(data: Data) -> Html {
                    <>
                        <h1>Hello World</h1>
                        <p>{data.message}</p>
                    </>
                }
            "},
            expect![[r#"
                record Data {
                  message: String,
                }

                fn Main(data: Data) -> Html {
                  fragment(
                    element(
                      tag: "h1",
                      attrs: [],
                      children: [
                        text("Hello World"),
                      ],
                    ),
                    element(
                      tag: "p",
                      attrs: [],
                      children: [
                        interpolate(data.message),
                      ],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_parameter_with_array_type() {
        accept(
            indoc! {"
                fn Main(items: Array[String]) -> Html {
                    for item in items { <div>{item}</div> }
                }
            "},
            expect![[r#"
                fn Main(items: Array[String]) -> Html {
                  for item in items {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(item),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_parameter_with_tuple_type() {
        accept(
            indoc! {"
                fn Main(pair: Tuple[Int, String]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(pair: Tuple[Int, String]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_nested_tuple_type() {
        accept(
            indoc! {"
                fn Main(rows: Array[Tuple[Int, Tuple[String, Bool]]]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(rows: Array[Tuple[Int, Tuple[String, Bool]]]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_one_tuple_type() {
        accept(
            indoc! {"
                fn Main(only: Tuple[Int], rows: Array[Tuple[String,]]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(only: Tuple[Int], rows: Array[Tuple[String]]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_parenthesized_type() {
        reject(
            indoc! {"
                fn Main(plain: (Int)) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected type name but got '('
                1 | fn Main(plain: (Int)) -> Html {
                  |                ^

                error: Expected token '->' but got ')'
                1 | fn Main(plain: (Int)) -> Html {
                  |                     ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_empty_tuple_type() {
        accept(
            indoc! {"
                fn Main(nothing: Tuple[], rows: Array[Tuple[]]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(nothing: Tuple[], rows: Array[Tuple[]]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_types() {
        accept(
            indoc! {"
                fn Main(row: StateFn[String, Int, Html], none: Fn[Int], nested: StateFn[Fn[Int, Int], Html,]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(row: StateFn[String, Int, Html], none: Fn[Int], nested: StateFn[Fn[Int, Int], Html]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_function_type_without_a_result() {
        reject(
            indoc! {"
                fn first(a: Fn[]) -> Int {
                  1
                }

                fn second(b: StateFn[ ]) -> Int {
                  2
                }
            "},
            expect![[r#"
                -- errors --
                error: Fn[] has no result type: the last type in the brackets is the result
                1 | fn first(a: Fn[]) -> Int {
                  |             ^^^^

                error: StateFn[] has no result type: the last type in the brackets is the result
                4 | 
                5 | fn second(b: StateFn[ ]) -> Int {
                  |              ^^^^^^^^^^
                -- ast --
                fn first() -> Int {
                  1
                }

                fn second() -> Int {
                  2
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mut_functions_statements_and_setters() {
        accept(
            indoc! {"
                mut fn twice(press: MutFn[Tuple[]]) -> Tuple[] {
                  press(); press()
                }
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  let reset = mut || set_count(0);
                  <button on:click={mut |_| { set_count(count + 1); match count > 2 { true => set_count(0), false => () } }}>
                    {count.to_string()}
                  </button>
                }
            "},
            expect![[r#"
                mut fn twice(press: MutFn[Tuple[]]) -> Tuple[] {
                  press();
                  press()
                }

                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  let reset = mut || set_count(0);
                  element(
                    tag: "button",
                    attrs: [
                      on:click: mut |_| {
                        set_count(add(count, 1));
                        match gt(count, 2) {
                          true => set_count(0),
                          false => (),
                        }
                      },
                    ],
                    children: [
                      interpolate(count.to_string()),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_pairs() {
        accept(
            indoc! {"
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  let (label,set_label)=create_state(\"none\");
                  <button on:click={mut |_| set_count(count + 1)}>{label}</button>
                }
            "},
            expect![[r#"
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  let (label, set_label) = create_state("none");
                  element(
                    tag: "button",
                    attrs: [
                      on:click: mut |_| set_count(add(count, 1)),
                    ],
                    children: [
                      interpolate(label),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_state_functions() {
        accept(
            indoc! {"
                state fn first(start: Int, f: StateFn[Int, Int]) -> Int {
                  let (value, set_value) = create_state(start); value
                }
                pub state fn Card() -> Html {
                  let count = state || -> Int { 0 };
                  <p>{count().to_string()}</p>
                }
            "},
            expect![[r#"
                state fn first(start: Int, f: StateFn[Int, Int]) -> Int {
                  let (value, set_value) = create_state(start);
                  value
                }

                pub state fn Card() -> Html {
                  let count = state || -> Int {
                    0
                  };
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      interpolate(count().to_string()),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_state_as_a_variable_name() {
        reject(
            indoc! {"
                fn Main(state: Int) -> Int {
                  state
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected identifier but got 'state'
                1 | fn Main(state: Int) -> Int {
                  |         ^^^^^

                error: Expected token '|' but got '}'
                2 |   state
                3 | }
                  | ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_state_without_fn() {
        reject(
            indoc! {"
                state first() -> Int {
                  0
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token 'fn' but got 'first'
                1 | state first() -> Int {
                  |       ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_lambdas() {
        accept(
            indoc! {"
                fn Main(labels: Array[String]) -> Html {
                    let double = |n: Int| -> Int { n * 2 };
                    let none = || 1;
                    <Rows labels={labels} row={state |label, depth: Int| {
                        let n = double(depth);
                        <li>{label}</li>
                    }}/>
                }
            "},
            expect![[r#"
                fn Main(labels: Array[String]) -> Html {
                  let double = |n: Int| -> Int {
                    mul(n, 2)
                  };
                  let none = || 1;
                  Rows(
                    attrs: [
                      labels: labels,
                      row: state |label, depth: Int| {
                        let n = double(depth);
                        element(
                          tag: "li",
                          attrs: [],
                          children: [
                            interpolate(label),
                          ],
                        )
                      },
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_lambda_body_that_extends_as_far_right_as_it_can() {
        accept(
            indoc! {"
                fn main() -> Bool {
                    let a = |n: Int| n + 1 == 2 || false;
                    let b = (|n: Int| n) == a;
                    let c = |x: Int, y: Int,| |z: Int| x + y + z;
                    let d = | | 1;
                    let e = mut || set(|curr| curr + 1);
                    let f = state |n| <b></b>;
                    true
                }
            "},
            expect![[r#"
                fn main() -> Bool {
                  let a = |n: Int| or(eq(add(n, 1), 2), false);
                  let b = eq(|n: Int| n, a);
                  let c = |x: Int, y: Int| |z: Int| add(add(x, y), z);
                  let d = || 1;
                  let e = mut || set(|curr| add(curr, 1));
                  let f = state |n| element(
                    tag: "b",
                    attrs: [],
                    children: [],
                  );
                  true
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_return_type_on_a_lambda_without_a_block() {
        reject(
            indoc! {"
                fn main() -> Int {
                    let a = |n: Int| -> Int n;
                    1
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '{' but got 'n'
                1 | fn main() -> Int {
                2 |     let a = |n: Int| -> Int n;
                  |                             ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_a_modifier_without_a_lambda() {
        reject(
            indoc! {"
                fn main() -> Int {
                    let a = mut 1;
                    1
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '|' but got '1'
                1 | fn main() -> Int {
                2 |     let a = mut 1;
                  |                 ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_without_a_body_and_resumes_at_the_next_declaration() {
        reject(
            indoc! {"
                fn Main() -> Html {
                    f(|x: Int|, 1)
                }
                fn Other() -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token ','
                1 | fn Main() -> Html {
                2 |     f(|x: Int|, 1)
                  |               ^
                -- ast --
                fn Main() -> Html {
                  f(1)
                }

                fn Other() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_parameter_with_array_of_record_type() {
        accept(
            indoc! {"
                record Section {
                  title: String,
                  items: Array[String],
                }

                fn Main(data: Array[Section]) -> Html {
                    for section in data {
                        <>
                            <h1>{section.title}</h1>
                            {for item in section.items {
                                <div>{item}</div>
                            }}
                        </>
                    }
                }
            "},
            expect![[r#"
                record Section {
                  title: String,
                  items: Array[String],
                }

                fn Main(data: Array[Section]) -> Html {
                  for section in data {
                    fragment(
                      element(
                        tag: "h1",
                        attrs: [],
                        children: [
                          interpolate(section.title),
                        ],
                      ),
                      interpolate(for item in section.items {
                        element(
                          tag: "div",
                          attrs: [],
                          children: [
                            interpolate(item),
                          ],
                        )
                      }),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_text_with_single_expression() {
        accept(
            "fn Main() -> Html {<h1>Hello {name}!</h1>}",
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "h1",
                    attrs: [],
                    children: [
                      text("Hello "),
                      interpolate(name),
                      text("!"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_text_with_multiple_expressions() {
        accept(
            "fn Main() -> Html {<p>User {user.name} has {user.count} items</p>}",
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      text("User "),
                      interpolate(user.name),
                      text(" has "),
                      interpolate(user.count),
                      text(" items"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_text_with_expression_at_start() {
        accept(
            "fn Main() -> Html {<span>{greeting} world!</span>}",
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: [
                      interpolate(greeting),
                      text(" world!"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_text_with_expression_at_end() {
        accept(
            "fn Main() -> Html {<div>Price: {price}</div>}",
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("Price: "),
                      interpolate(price),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_text_with_only_expression() {
        accept(
            "fn Main() -> Html {<h2>{title}</h2>}",
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "h2",
                    attrs: [],
                    children: [
                      interpolate(title),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_empty_expression_in_text() {
        reject(
            "fn Main() -> Html {<div>Empty: {}</div>}",
            expect![[r#"
                -- errors --
                error: Unexpected token '}'
                1 | fn Main() -> Html {<div>Empty: {}</div>}
                  |                                 ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("Empty:"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_complex_expression_in_text() {
        accept(
            r#"fn Main() -> Html {<p>Status: {user.profile.status == "active"}</p>}"#,
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      text("Status: "),
                      interpolate(eq(user.profile.status, "active")),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_adjacent_expressions_in_text() {
        accept(
            "fn Main() -> Html {<span>{first}{second}</span>}",
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: [
                      interpolate(first),
                      interpolate(second),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_text_expression_with_string_containing_html() {
        accept(
            r#"fn Main() -> Html {<div>{"<div></div>"}</div>}"#,
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate("<div></div>"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_incomplete_record_declaration() {
        reject(
            indoc! {"
                record
                fn Main() -> Html {
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected identifier but got 'fn'
                1 | record
                2 | fn Main() -> Html {
                  | ^^

                error: Function 'Main' has an empty body: a function body must be a single expression
                1 | record
                2 | fn Main() -> Html {
                  |    ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_field_preceded_by_extra_identifier() {
        reject(
            "enum E { V { i a: Array[Int] } }",
            expect![[r#"
                -- errors --
                error: Expected token ':' but got 'a'
                1 | enum E { V { i a: Array[Int] } }
                  |                ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_enum_variant_body_closed_by_a_right_paren() {
        reject(
            indoc! {"
                enum E { A0, B1 {) }
                fn f() -> Int { 1 }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '}' but got ')'
                1 | enum E { A0, B1 {) }
                  |                  ^
                -- ast --
                fn f() -> Int {
                  1
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_text_after_page_name() {
        reject(
            indoc! {"
                page P x { fn body() -> Html { 1 } }
                fn f() -> Int { 1 }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '(' but got 'x'
                1 | page P x { fn body() -> Html { 1 } }
                  |        ^
                -- ast --
                fn f() -> Int {
                  1
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_page_with_a_lowercase_name() {
        reject(
            indoc! {"
                page foo(x: ) { fn body() -> Html { 1 } }
                fn f() -> Int { 1 }
            "},
            expect![[r#"
                -- errors --
                error: Type name must start with an uppercase letter
                1 | page foo(x: ) { fn body() -> Html { 1 } }
                  |      ^^^

                error: Expected type name but got ')'
                1 | page foo(x: ) { fn body() -> Html { 1 } }
                  |             ^
                -- ast --
                fn f() -> Int {
                  1
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_a_page_with_an_invalid_name() {
        reject(
            indoc! {"
                page 123 { fn body() -> Html { 1 } }
                fn f() -> Int { 1 }
            "},
            expect![[r#"
                -- errors --
                error: Expected identifier but got '123'
                1 | page 123 { fn body() -> Html { 1 } }
                  |      ^^^
                -- ast --
                fn f() -> Int {
                  1
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_a_page_with_an_unclosed_parameter_list() {
        reject(
            indoc! {"
                page P(x: Int { fn body() -> Html { 1 } }
                fn f() -> Int { 1 }
            "},
            expect![[r#"
                -- errors --
                error: Expected token ')' but got '{'
                1 | page P(x: Int { fn body() -> Html { 1 } }
                  |               ^
                -- ast --
                fn f() -> Int {
                  1
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_member_missing_its_parameter_list() {
        reject(
            indoc! {"
                page P { fn body) -> Html { 1 } }
                fn f() -> Int { 1 }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '(' but got ')'
                1 | page P { fn body) -> Html { 1 } }
                  |                 ^
                -- ast --
                fn f() -> Int {
                  1
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_a_page_member_with_a_broken_signature() {
        reject(
            indoc! {"
                page P {
                  fn head) -> Html { 1 }
                  fn body() -> Html { 2 }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '(' but got ')'
                1 | page P {
                2 |   fn head) -> Html { 1 }
                  |          ^
                -- ast --
                page P() {
                  fn body() -> Html {
                    2
                  }
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_a_page_member_missing_its_body_braces() {
        reject(
            indoc! {"
                page P {
                  fn head() -> Html 1
                  fn body() -> Html { 2 }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '{' but got '1'
                1 | page P {
                2 |   fn head() -> Html 1
                  |                     ^
                -- ast --
                page P() {
                  fn body() -> Html {
                    2
                  }
                }
            "#]],
        );
    }

    #[test]
    fn recovers_after_a_page_member_missing_its_name() {
        reject(
            indoc! {"
                page P {
                  fn ) -> Html { 1 }
                  fn body() -> Html { 2 }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected identifier but got ')'
                1 | page P {
                2 |   fn ) -> Html { 1 }
                  |      ^
                -- ast --
                page P() {
                  fn body() -> Html {
                    2
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_text_before_function() {
        reject(
            indoc! {"
                foo
                fn Main() -> Html {
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token 'foo'
                1 | foo
                  | ^^^

                error: Function 'Main' has an empty body: a function body must be a single expression
                1 | foo
                2 | fn Main() -> Html {
                  |    ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_in_template() {
        accept(
            indoc! {r#"
                enum Color {Red, Green, Blue}

                fn Main(color: Color) -> Html {
                    <>{match color {Color::Red => "red", Color::Blue => "blue"}}</>
                }
            "#},
            expect![[r#"
                enum Color {
                  Red,
                  Green,
                  Blue,
                }

                fn Main(color: Color) -> Html {
                  fragment(
                    interpolate(match color {
                      Color::Red => "red",
                      Color::Blue => "blue",
                    }),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_in_attribute() {
        accept(
            indoc! {r#"
                enum Color {Red, Green, Blue}

                fn Main(color: Color) -> Html {
                    <div class={match color {Color::Red => "text-red", Color::Blue => "text-blue"}}></div>
                }
            "#},
            expect![[r#"
                enum Color {
                  Red,
                  Green,
                  Blue,
                }

                fn Main(color: Color) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: match color {
                        Color::Red => "text-red",
                        Color::Blue => "text-blue",
                      },
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_multiline_arms() {
        accept(
            indoc! {r#"
                enum Status {Active, Inactive, Pending}

                fn Main(status: Status) -> Html {
                    <>
                        {match status {
                            Status::Active => "active",
                            Status::Inactive => "inactive",
                            Status::Pending => "pending",
                        }}
                    </>
                }
            "#},
            expect![[r#"
                enum Status {
                  Active,
                  Inactive,
                  Pending,
                }

                fn Main(status: Status) -> Html {
                  fragment(
                    interpolate(match status {
                      Status::Active => "active",
                      Status::Inactive => "inactive",
                      Status::Pending => "pending",
                    }),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_string_fallback() {
        accept(
            indoc! {r#"
                fn Main(name?: String = "World") -> Html {
                    <div>{name}</div>
                }
            "#},
            expect![[r#"
                fn Main(name?: String = "World") -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(name),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_int_fallback() {
        accept(
            indoc! {"
                fn Main(count?: Int = 42) -> Html {
                    <span>{count}</span>
                }
            "},
            expect![[r#"
                fn Main(count?: Int = 42) -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: [
                      interpolate(count),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_bool_fallback() {
        accept(
            indoc! {"
                fn Main(enabled?: Bool = true) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(enabled?: Bool = true) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mixed_required_and_optional_parameters() {
        accept(
            indoc! {r#"
                fn Main(name: String, role?: String = "user", active?: Bool = true) -> Html {
                    <div>{name}</div>
                }
            "#},
            expect![[r#"
                fn Main(name: String, role?: String = "user", active?: Bool = true) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(name),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_array_fallback() {
        accept(
            indoc! {r#"
                fn Main(items?: Array[String] = ["a", "b"]) -> Html {
                    for item in items { <>{item}</> }
                }
            "#},
            expect![[r#"
                fn Main(items?: Array[String] = ["a", "b"]) -> Html {
                  for item in items {
                    fragment(
                      interpolate(item),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_record_fallback() {
        accept(
            indoc! {r#"
                record Config { debug: Bool, timeout: Int }
                fn Main(config?: Config = Config {debug: false, timeout: 30}) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                record Config {
                  debug: Bool,
                  timeout: Int,
                }

                fn Main(config?: Config = Config {debug: false, timeout: 30}) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_enum_fallback() {
        accept(
            indoc! {"
                enum Status { Active, Inactive, Pending }
                fn Main(status?: Status = Status::Active) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                enum Status {
                  Active,
                  Inactive,
                  Pending,
                }

                fn Main(status?: Status = Status::Active) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_parameter_with_option_type() {
        accept(
            indoc! {"
                fn Main(name: Option[String]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(name: Option[String]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_none_fallback() {
        accept(
            indoc! {"
                fn Main(name?: Option[String] = None) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(name?: Option[String] = None) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_some_fallback() {
        accept(
            indoc! {r#"
                fn Main(name?: Option[String] = Some("default")) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                fn Main(name?: Option[String] = Some("default")) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_int_array_fallback() {
        accept(
            indoc! {"
                fn Main(offsets?: Array[Int] = [1, 2]) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(offsets?: Array[Int] = [1, 2]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_parameter_with_empty_fragment_fallback() {
        accept(
            indoc! {"
                fn Main(children?: Html = <></>) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                fn Main(children?: Html = fragment()) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_malformed_fallback_value() {
        reject(
            indoc! {"
                fn Main(x?: Int = = 1, y: Int) -> Html {
                    <div></div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token '='
                1 | fn Main(x?: Int = = 1, y: Int) -> Html {
                  |                   ^
                -- ast --
                fn Main(y: Int) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_empty_arm() {
        accept(
            indoc! {r#"
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(y) => <>found {y}</>,
                        None => <></>,
                    }
                }
            "#},
            expect![[r#"
                fn Main(x: Option[String]) -> Html {
                  match x {
                    Some(y) => fragment(
                      text("found "),
                      interpolate(y),
                    ),
                    None => fragment(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_enum_variant_fields_in_arms() {
        accept(
            indoc! {r#"
                enum Outcome { Success {value: Int}, Failure {message: String} }
                fn Main(r: Outcome) -> Html {
                    match r {
                        Outcome::Success{value: v} => <>Success: {v}</>,
                        Outcome::Failure{message: m} => <>Error: {m}</>,
                    }
                }
            "#},
            expect![[r#"
                enum Outcome {
                  Success {value: Int},
                  Failure {message: String},
                }

                fn Main(r: Outcome) -> Html {
                  match r {
                    Outcome::Success {value: v} => fragment(
                      text("Success: "),
                      interpolate(v),
                    ),
                    Outcome::Failure {message: m} => fragment(
                      text("Error: "),
                      interpolate(m),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_enum_expression_subject() {
        accept(
            indoc! {r#"
                enum Status { Active {name: String}, Inactive }
                fn Main() -> Html {
                    match (Status::Active {name: "test"}) {
                        Status::Active{name: n} => <>{n}</>,
                        Status::Inactive => <>none</>,
                    }
                }
            "#},
            expect![[r#"
                enum Status {
                  Active {name: String},
                  Inactive,
                }

                fn Main() -> Html {
                  match Status::Active {name: "test"} {
                    Status::Active {name: n} => fragment(
                      interpolate(n),
                    ),
                    Status::Inactive => fragment(
                      text("none"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_nested_let_blocks() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    let a: Int = 1;
                    let b: Int = 2;
                    <div>{a} + {b}</div>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  let a: Int = 1;
                  let b: Int = 2;
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(a),
                      text(" + "),
                      interpolate(b),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_with_multiple_bindings() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    let first: String = "Hello";
                    let second: String = "World";
                    <div>{first} {second}</div>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  let first: String = "Hello";
                  let second: String = "World";
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(first),
                      text(" "),
                      interpolate(second),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_multiple_sibling_let_blocks() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    <>
                        {
                            let a: String = "Hello";
                            <>{a}</>
                        }
                        {
                            let b: String = "World";
                            <>{b}</>
                        }
                    </>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    interpolate({
                      let a: String = "Hello";
                      fragment(
                        interpolate(a),
                      )
                    }),
                    interpolate({
                      let b: String = "World";
                      fragment(
                        interpolate(b),
                      )
                    }),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_after_html_element() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    <>
                        <div>First</div>
                        {
                            let name: String = "World";
                            <div>Hello {name}</div>
                        }
                    </>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("First"),
                      ],
                    ),
                    interpolate({
                      let name: String = "World";
                      element(
                        tag: "div",
                        attrs: [],
                        children: [
                          text("Hello "),
                          interpolate(name),
                        ],
                      )
                    }),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_before_html_element() {
        accept(
            indoc! {r#"
                fn Main() -> Html {
                    <>
                        {
                            let name: String = "World";
                            <div>Hello {name}</div>
                        }
                        <div>Last</div>
                    </>
                }
            "#},
            expect![[r#"
                fn Main() -> Html {
                  fragment(
                    interpolate({
                      let name: String = "World";
                      element(
                        tag: "div",
                        attrs: [],
                        children: [
                          text("Hello "),
                          interpolate(name),
                        ],
                      )
                    }),
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Last"),
                      ],
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_top_level_html_element() {
        reject(
            "<div></div>",
            expect![[r#"
                -- errors --
                error: Unexpected token '<'
                1 | <div></div>
                  | ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_page_without_parentheses() {
        accept(
            indoc! {"
                page Index {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }
            "},
            expect![[r#"
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_parameters() {
        accept(
            indoc! {"
                page Index(name: String, count: Int) {
                  fn body() -> Html {
                      <div>{name}: {count}</div>
                  }
                }
            "},
            expect![[r#"
                page Index(name: String, count: Int) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(name),
                        text(": "),
                        interpolate(count),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_markup_call() {
        accept(
            indoc! {"
                fn Header(title: String) -> Html {
                    <h1>{title}</h1>
                }

                page Index(title: String) {
                  fn body() -> Html {
                      <Header title={title} />
                  }
                }
            "},
            expect![[r#"
                fn Header(title: String) -> Html {
                  element(
                    tag: "h1",
                    attrs: [],
                    children: [
                      interpolate(title),
                    ],
                  )
                }

                page Index(title: String) {
                  fn body() -> Html {
                    Header(
                      attrs: [
                        title: title,
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_multiple_pages() {
        accept(
            indoc! {"
                page Index() {
                  fn body() -> Html {
                      <div>Index</div>
                  }
                }

                page About() {
                  fn body() -> Html {
                      <div>About</div>
                  }
                }
            "},
            expect![[r#"
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Index"),
                      ],
                    )
                  }
                }

                page About() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("About"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_let_binding_with_reserved_name() {
        reject(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    let default: String = "x";
                    <div></div>
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: Variable name is a reserved word
                2 |   fn body() -> Html {
                3 |     let default: String = "x";
                  |         ^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_reserved_name() {
        reject(
            indoc! {"
                page Error() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }
            "},
            expect![[r#"
                -- errors --
                error: Type name 'Error' is a reserved word
                1 | page Error() {
                  |      ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_function_with_reserved_name() {
        reject(
            indoc! {"
                fn Error() -> Html {
                    <div>Hello</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Type name 'Error' is a reserved word
                1 | fn Error() -> Html {
                  |    ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_markup_call_with_invalid_character() {
        reject(
            indoc! {"
                fn Card() -> Html {
                    <Foo-Bar />
                }
            "},
            expect![[r#"
                -- errors --
                error: Type name contains invalid character: '-'
                1 | fn Card() -> Html {
                2 |     <Foo-Bar />
                  |      ^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_lowercase_name() {
        reject(
            indoc! {"
                page index() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }
            "},
            expect![[r#"
                -- errors --
                error: Type name must start with an uppercase letter
                1 | page index() {
                  |      ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_optional_parameter() {
        reject(
            indoc! {r#"
                page Index(name?: String = "World") {
                  fn body() -> Html {
                      <div>Hello {name}</div>
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: Optional parameters are not allowed on pages
                1 | page Index(name?: String = "World") {
                  |            ^^^^^
                -- ast --
                page Index(name?: String = "World") {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello "),
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_declaration() {
        accept(
            indoc! {r#"
                page Index(name: String) {
                    fn head() -> Html {
                        <title>My page</title>
                    }
                    fn body() -> Html {
                        <div>Hello {name}</div>
                    }
                }
            "#},
            expect![[r#"
                page Index(name: String) {
                  fn head() -> Html {
                    element(
                      tag: "title",
                      attrs: [],
                      children: [
                        text("My page"),
                      ],
                    )
                  }
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello "),
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_declaration_without_head() {
        accept(
            indoc! {"
                page Index() {
                    fn body() -> Html {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_declaration_without_body() {
        reject(
            indoc! {"
                page Index() {
                    fn head() -> Html {
                        <title>My page</title>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected a 'fn body() -> Html' member
                4 |     }
                5 | }
                  | ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_page_member_with_an_unknown_name() {
        reject(
            indoc! {"
                page Index() {
                    fn footer() -> Html {
                        <div>Bye</div>
                    }
                    fn body() -> Html {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Unknown page member 'footer': expected 'head' or 'body'
                1 | page Index() {
                2 |     fn footer() -> Html {
                  |        ^^^^^^
                -- ast --
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_duplicate_page_member() {
        reject(
            indoc! {"
                page Index() {
                    fn body() -> Html {
                        <div>Hello</div>
                    }
                    fn body() -> Html {
                        <div>Again</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Duplicate page member 'body'
                4 |     }
                5 |     fn body() -> Html {
                  |        ^^^^
                -- ast --
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_member_with_parameters() {
        reject(
            indoc! {"
                page Index() {
                    fn body(name: String) -> Html {
                        <div>{name}</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Page member 'body' cannot have parameters
                1 | page Index() {
                2 |     fn body(name: String) -> Html {
                  |             ^^^^
                -- ast --
                page Index() {
                  fn body(name: String) -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_member_with_type_parameters() {
        reject(
            indoc! {"
                page Index() {
                    fn body[T]() -> Html {
                        <div></div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Page member 'body' cannot have parameters
                1 | page Index() {
                2 |     fn body[T]() -> Html {
                  |             ^
                -- ast --
                page Index() {
                  fn body[T]() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_member_with_a_rest_parameter() {
        reject(
            indoc! {"
                page Index() {
                    fn body(...rest: HtmlDivParams) -> Html {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Page member 'body' cannot have parameters
                1 | page Index() {
                2 |     fn body(...rest: HtmlDivParams) -> Html {
                  |             ^^^^^^^
                -- ast --
                page Index() {
                  fn body(...rest: HtmlDivParams) -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_member_that_does_not_return_a_fragment() {
        reject(
            indoc! {"
                page Index() {
                    fn body() -> String {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Page member 'body' must return Html
                1 | page Index() {
                2 |     fn body() -> String {
                  |                  ^^^^^^
                -- ast --
                page Index() {
                  fn body() -> String {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_pub_on_a_page_member() {
        reject(
            indoc! {"
                page Index() {
                    pub fn body() -> Html {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: 'pub' is not allowed here
                1 | page Index() {
                2 |     pub fn body() -> Html {
                  |     ^^^
                -- ast --
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_the_state_modifier_on_a_page_member() {
        accept(
            indoc! {"
                page Index() {
                    fn head() -> Html {
                        <title>A</title>
                    }
                    state fn body() -> Html {
                        let (count, set_count) = create_state(0);
                        <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                    }
                }
            "},
            expect![[r#"
                page Index() {
                  fn head() -> Html {
                    element(
                      tag: "title",
                      attrs: [],
                      children: [
                        text("A"),
                      ],
                    )
                  }
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
                    element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_| set_count(|n| add(n, 1)),
                      ],
                      children: [
                        interpolate(count.to_string()),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_the_mut_modifier_on_a_page_member() {
        reject(
            indoc! {"
                page Index() {
                    mut fn body() -> Html {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected 'fn head' or 'fn body'
                1 | page Index() {
                2 |     mut fn body() -> Html {
                  |     ^^^

                error: Unexpected token '}'
                4 |     }
                5 | }
                  | ^
                -- ast --
                mut fn body() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("Hello"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_non_member_token_inside_a_page() {
        reject(
            indoc! {"
                page Index() {
                    <div>Hello</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected 'fn head' or 'fn body'
                1 | page Index() {
                2 |     <div>Hello</div>
                  |     ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_end_of_input_inside_a_page() {
        reject(
            indoc! {"
                page Index() {
                    fn body() -> Html {
                        <div>Hello</div>
                    }
            "},
            expect![[r#"
                -- errors --
                error: Unmatched '{'
                1 | page Index() {
                  |              ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn keeps_parsing_page_members_after_one_fails() {
        reject(
            indoc! {"
                page Index() {
                    fn head() -> Html {
                        hello world
                    }
                    fn body() -> Html {
                        <div>Hello</div>
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '}' but got 'world'
                2 |     fn head() -> Html {
                3 |         hello world
                  |               ^^^^^
                -- ast --
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn reports_a_page_body_member_that_fails_to_parse_once() {
        reject(
            indoc! {"
                page Index() {
                    fn body() -> Html {
                        hello world
                    }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '}' but got 'world'
                2 |     fn body() -> Html {
                3 |         hello world
                  |               ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_an_empty_body_on_a_function_without_the_fragment_hint() {
        reject(
            indoc! {"
                fn f() -> Int {
                }
            "},
            expect![[r#"
                -- errors --
                error: Function 'f' has an empty body: a function body must be a single expression
                1 | fn f() -> Int {
                  |    ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_page_declaration_with_body_before_head() {
        accept(
            indoc! {"
                page Index() {
                    fn body() -> Html {
                        <div>Hello</div>
                    }
                    fn head() -> Html {
                        <title>My page</title>
                    }
                }
            "},
            expect![[r#"
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello"),
                      ],
                    )
                  }
                  fn head() -> Html {
                    element(
                      tag: "title",
                      attrs: [],
                      children: [
                        text("My page"),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_page_with_an_empty_body() {
        reject(
            indoc! {"
                page Index() {
                  fn body() -> Html {
                  }
                }
            "},
            expect![[r#"
                -- errors --
                error: Function 'body' has an empty body: a function body must be a single expression
                1 | page Index() {
                2 |   fn body() -> Html {
                  |      ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_match_on_bool() {
        accept(
            indoc! {"
                page Index(show: Bool) {
                  fn body() -> Html {
                      match show {
                        true => <div>Visible</div>,
                        false => <></>,
                      }
                  }
                }
            "},
            expect![[r#"
                page Index(show: Bool) {
                  fn body() -> Html {
                    match show {
                      true => element(
                        tag: "div",
                        attrs: [],
                        children: [
                          text("Visible"),
                        ],
                      ),
                      false => fragment(),
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_for_loop() {
        accept(
            indoc! {"
                page Index(items: Array[String]) {
                  fn body() -> Html {
                      for item in items { <div>{item}</div> }
                  }
                }
            "},
            expect![[r#"
                page Index(items: Array[String]) {
                  fn body() -> Html {
                    for item in items {
                      element(
                        tag: "div",
                        attrs: [],
                        children: [
                          interpolate(item),
                        ],
                      )
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_let_binding() {
        accept(
            indoc! {r#"
                page Index() {
                  fn body() -> Html {
                      let name: String = "World";
                      <div>Hello {name}</div>
                  }
                }
            "#},
            expect![[r#"
                page Index() {
                  fn body() -> Html {
                    let name: String = "World";
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello "),
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_void_elements() {
        accept(
            indoc! {"
                page Index() {
                  fn body() -> Html {
                      <div>
                          <br />
                          <input type=\"text\" />
                          <hr />
                      </div>
                  }
                }
            "},
            expect![[r#"
                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        element(
                          tag: "br",
                          attrs: [],
                        ),
                        element(
                          tag: "input",
                          attrs: [
                            type: "text",
                          ],
                        ),
                        element(
                          tag: "hr",
                          attrs: [],
                        ),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_trailing_comma_in_params() {
        accept(
            indoc! {"
                page Index(name: String,) {
                  fn body() -> Html {
                      <div>{name}</div>
                  }
                }
            "},
            expect![[r#"
                page Index(name: String) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_match_expression() {
        accept(
            indoc! {"
                page Index(value: Option[String]) {
                  fn body() -> Html {
                      match value {
                          Some(s) => <div>{s}</div>,
                          None => <div>No value</div>,
                      }
                  }
                }
            "},
            expect![[r#"
                page Index(value: Option[String]) {
                  fn body() -> Html {
                    match value {
                      Some(s) => element(
                        tag: "div",
                        attrs: [],
                        children: [
                          interpolate(s),
                        ],
                      ),
                      None => element(
                        tag: "div",
                        attrs: [],
                        children: [
                          text("No value"),
                        ],
                      ),
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_nested_functions() {
        accept(
            indoc! {"
                fn Header(title: String) -> Html {
                    <h1>{title}</h1>
                }

                fn Footer() -> Html {
                    <p>Copyright 2024</p>
                }

                page Index(title: String) {
                  fn body() -> Html {
                      <div>
                          <Header title={title} />
                          <main>Content</main>
                          <Footer />
                      </div>
                  }
                }
            "},
            expect![[r#"
                fn Header(title: String) -> Html {
                  element(
                    tag: "h1",
                    attrs: [],
                    children: [
                      interpolate(title),
                    ],
                  )
                }

                fn Footer() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      text("Copyright 2024"),
                    ],
                  )
                }

                page Index(title: String) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        Header(
                          attrs: [
                            title: title,
                          ],
                        ),
                        element(
                          tag: "main",
                          attrs: [],
                          children: [
                            text("Content"),
                          ],
                        ),
                        Footer(
                          attrs: [],
                        ),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_between_functions() {
        accept(
            indoc! {"
                fn Header() -> Html {
                    <h1>Header</h1>
                }

                page Index() {
                  fn body() -> Html {
                      <div>Index</div>
                  }
                }

                fn Footer() -> Html {
                    <p>Footer</p>
                }
            "},
            expect![[r#"
                fn Header() -> Html {
                  element(
                    tag: "h1",
                    attrs: [],
                    children: [
                      text("Header"),
                    ],
                  )
                }

                page Index() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Index"),
                      ],
                    )
                  }
                }

                fn Footer() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      text("Footer"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_optional_parameter_without_fallback_value() {
        reject(
            indoc! {r#"
                page Index(name?: String) {
                  fn body() -> Html {
                      <div>Hello {name}</div>
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: Optional parameters are not allowed on pages
                1 | page Index(name?: String) {
                  |            ^^^^^
                -- ast --
                page Index(name: String) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello "),
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_fallback_value_on_required_parameter() {
        reject(
            indoc! {r#"
                page Index(name: String = "World") {
                  fn body() -> Html {
                      <div>Hello {name}</div>
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: Optional parameters are not allowed on pages
                1 | page Index(name: String = "World") {
                  |                           ^^^^^^^
                -- ast --
                page Index(name?: String = "World") {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        text("Hello "),
                        interpolate(name),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_multiple_params_mixed_optional() {
        reject(
            indoc! {r#"
                page Index(required: String, optional?: Int = 42) {
                  fn body() -> Html {
                      <div>{required}: {optional}</div>
                  }
                }
            "#},
            expect![[r#"
                -- errors --
                error: Optional parameters are not allowed on pages
                1 | page Index(required: String, optional?: Int = 42) {
                  |                              ^^^^^^^^^
                -- ast --
                page Index(required: String, optional?: Int = 42) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(required),
                        text(": "),
                        interpolate(optional),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_bare_text_as_a_page_body() {
        reject(
            indoc! {"
                page Test() {
                  fn body() -> Html {
                    hello world
                  }
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '}' but got 'world'
                2 |   fn body() -> Html {
                3 |     hello world
                  |           ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_escape_sequences_in_strings() {
        accept(
            indoc! {r#"
                fn Test() -> Html {
                    <>
                        {"hello\nworld"}
                        {"tab\there"}
                        {"back\\slash"}
                        {"quote\"here"}
                    </>
                }
            "#},
            expect![[r#"
                fn Test() -> Html {
                  fragment(
                    interpolate("hello\nworld"),
                    interpolate("tab\there"),
                    interpolate("back\\slash"),
                    interpolate("quote\"here"),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_unknown_escape_sequences() {
        // Reported when the literal is cooked, not while parsing.
        accept(
            r#"fn f() -> String {"invalid\q"}"#,
            expect![[r#"
                fn f() -> String {
                  "invalid\q"
                }
            "#]],
        );
    }

    #[test]
    fn accepts_rest_param() {
        accept(
            indoc! {r#"
                fn Foo(class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                  <div ...rest></div>
                }
            "#},
            expect![[r#"
                fn Foo(class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_malformed_rest_rows() {
        reject(
            indoc! {r#"
                fn A(...rest) -> Html {
                  <div/>
                }
                fn B(...rest: 1) -> Html {
                  <div/>
                }
                fn C(...rest: Omit["id"]) -> Html {
                  <div/>
                }
                fn D(...rest: Omit[HtmlDivParams]) -> Html {
                  <div/>
                }
                fn E(...rest: Omit[HtmlDivParams, id]) -> Html {
                  <div/>
                }
                fn F(...rest: Params) -> Html {
                  <div/>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Expected token ':' but got ')'
                 1 | fn A(...rest) -> Html {
                   |             ^

                error: Expected a row such as Params[F] or HtmlInputParams but got '1'
                 3 | }
                 4 | fn B(...rest: 1) -> Html {
                   |               ^

                error: Omit[] starts with the row to omit names from
                 6 | }
                 7 | fn C(...rest: Omit["id"]) -> Html {
                   |                    ^^^^

                error: Omit[] needs at least one name after the row
                 9 | }
                10 | fn D(...rest: Omit[HtmlDivParams]) -> Html {
                   |               ^^^^^^^^^^^^^^^^^^^

                error: A name in Omit[] is written as a string, as in "class"
                12 | }
                13 | fn E(...rest: Omit[HtmlDivParams, id]) -> Html {
                   |                                   ^^

                error: Expected token '[' but got ')'
                15 | }
                16 | fn F(...rest: Params) -> Html {
                   |                     ^
                -- ast --
                fn A() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn B() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn C() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn D() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn E() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn F() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_param_not_last() {
        reject(
            indoc! {r#"
                fn Foo(...rest: Omit[HtmlDivParams, "children"], a: String, b: String) -> Html {
                  <div ...rest></div>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Rest parameter must be the last parameter
                1 | fn Foo(...rest: Omit[HtmlDivParams, "children"], a: String, b: String) -> Html {
                  |        ^^^^^^^
                -- ast --
                fn Foo(a: String, b: String, ...rest: Omit[HtmlDivParams, "children"]) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rows_that_are_not_elements() {
        reject(
            indoc! {r#"
                fn A(...rest: HtmlParams) -> Html {
                  <div/>
                }
                fn B(...rest: HtmlHtmlParams) -> Html {
                  <div/>
                }
                fn C(...rest: HtmlDIVParams) -> Html {
                  <div/>
                }
                fn D(...rest: DivParams) -> Html {
                  <div/>
                }
                fn E(...rest: Omit[HtmlFooParams, "a"]) -> Html {
                  <div/>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Row HtmlParams is not defined
                 1 | fn A(...rest: HtmlParams) -> Html {
                   |               ^^^^^^^^^^

                error: Row HtmlHtmlParams is not defined
                 3 | }
                 4 | fn B(...rest: HtmlHtmlParams) -> Html {
                   |               ^^^^^^^^^^^^^^

                error: Row HtmlDIVParams is not defined
                 6 | }
                 7 | fn C(...rest: HtmlDIVParams) -> Html {
                   |               ^^^^^^^^^^^^^

                error: Row DivParams is not defined
                 9 | }
                10 | fn D(...rest: DivParams) -> Html {
                   |               ^^^^^^^^^

                error: Row HtmlFooParams is not defined
                12 | }
                13 | fn E(...rest: Omit[HtmlFooParams, "a"]) -> Html {
                   |                    ^^^^^^^^^^^^^

                error: Omit[] starts with the row to omit names from
                12 | }
                13 | fn E(...rest: Omit[HtmlFooParams, "a"]) -> Html {
                   |                                   ^^^
                -- ast --
                fn A() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn B() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn C() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn D() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }

                fn E() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_element_rows_as_type_names() {
        reject(
            indoc! {r#"
                record HtmlDivParams {
                  a: String,
                }
                fn A(a: HtmlSpanParams) -> Html {
                  <div/>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Type name 'HtmlDivParams' is a reserved word
                1 | record HtmlDivParams {
                  |        ^^^^^^^^^^^^^

                error: Type name 'HtmlSpanParams' is a reserved word
                3 | }
                4 | fn A(a: HtmlSpanParams) -> Html {
                  |         ^^^^^^^^^^^^^^
                -- ast --
                fn A() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_duplicate_rest_param() {
        reject(
            indoc! {r#"
                fn Foo(...a: Omit[HtmlDivParams, "children"], ...b: HtmlDivParams) -> Html {
                  <div ...a></div>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Rest parameter must be the last parameter
                1 | fn Foo(...a: Omit[HtmlDivParams, "children"], ...b: HtmlDivParams) -> Html {
                  |        ^^^^

                error: At most one rest parameter is allowed
                1 | fn Foo(...a: Omit[HtmlDivParams, "children"], ...b: HtmlDivParams) -> Html {
                  |                                               ^^^^
                -- ast --
                fn Foo(...a: Omit[HtmlDivParams, "children"]) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...a,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_spread_attribute_on_element() {
        accept(
            indoc! {r#"
                fn Foo(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest></button>
                }
            "#},
            expect![[r#"
                fn Foo(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      ...rest,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_spread_attribute_on_function() {
        accept(
            indoc! {r#"
                fn Foo(children: Html) -> Html {
                  <div>{children}</div>
                }
                fn Bar(...rest: Omit[Params[Foo], "children"]) -> Html {
                  <Foo ...rest></Foo>
                }
            "#},
            expect![[r#"
                fn Foo(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(children),
                    ],
                  )
                }

                fn Bar(...rest: Omit[Params[Foo], "children"]) -> Html {
                  Foo(
                    attrs: [
                      ...rest,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_spread_attribute_with_uppercase_name() {
        reject(
            indoc! {r#"
                fn Foo() -> Html {
                  <button ...Bar></button>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Variable name must be lowercase (found uppercase: 'B')
                1 | fn Foo() -> Html {
                2 |   <button ...Bar></button>
                  |              ^^^
                -- ast --
                fn Foo() -> Html {
                  element(
                    tag: "button",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_spread_attribute_with_leading_underscore() {
        reject(
            indoc! {r#"
                fn Foo() -> Html {
                  <button ..._x></button>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Variable name cannot start with underscore
                1 | fn Foo() -> Html {
                2 |   <button ..._x></button>
                  |              ^^
                -- ast --
                fn Foo() -> Html {
                  element(
                    tag: "button",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration() {
        accept(
            indoc! {"
                fn foo(x: Int) -> Int {
                  x + 10
                }

                fn Foo() -> Html {
                  <div>
                    {for x in 0..=foo(10) {
                      <>{x.to_string()}</>
                    }}
                    {foo(10)}
                  </div>
                }
            "},
            expect![[r#"
                fn foo(x: Int) -> Int {
                  add(x, 10)
                }

                fn Foo() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(for x in range_inclusive(0, foo(10)) {
                        fragment(
                          interpolate(x.to_string()),
                        )
                      }),
                      interpolate(foo(10)),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_with_empty_params() {
        accept(
            indoc! {"
                fn answer() -> Int {
                  42
                }
            "},
            expect![[r#"
                fn answer() -> Int {
                  42
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_with_multiple_params() {
        accept(
            indoc! {"
                fn clamp(value: Int, low: Int, high: Int) -> Int {
                  value
                }
            "},
            expect![[r#"
                fn clamp(value: Int, low: Int, high: Int) -> Int {
                  value
                }
            "#]],
        );
    }

    #[test]
    fn accepts_import_of_function() {
        accept(
            indoc! {"
                import other::foo

                fn bar() -> Int {
                  foo()
                }
            "},
            expect![[r#"
                import other::foo

                fn bar() -> Int {
                  foo()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_import_with_trivia_around_path_separators() {
        accept(
            indoc! {"
                import other :: nested
                  ::
                  foo
                import lib // module
                  ::Button

                fn bar() -> Int {
                  foo()
                }
            "},
            expect![[r#"
                import other::nested::foo

                import lib::Button

                fn bar() -> Int {
                  foo()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_import_of_invalid_function_name() {
        reject(
            indoc! {"
                import other::foo_

                fn bar() -> Int {
                  foo()
                }
            "},
            expect![[r#"
                -- errors --
                error: Variable name cannot end with underscore
                1 | import other::foo_
                  |               ^^^^
                -- ast --
                fn bar() -> Int {
                  foo()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_function_without_return_type() {
        reject(
            indoc! {"
                fn foo(x: Int) {
                  x
                }
            "},
            expect![[r#"
                -- errors --
                error: Function 'foo' is missing a return type annotation
                1 | fn foo(x: Int) {
                  |    ^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_function_with_colon_before_return_type() {
        reject(
            indoc! {"
                fn foo(): Int {
                  1
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '->' but got ':'
                1 | fn foo(): Int {
                  |         ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_function_without_parameter_parens() {
        reject(
            indoc! {"
                fn foo -> Int {
                  1
                }
            "},
            expect![[r#"
                -- errors --
                error: Expected token '(' but got '->'
                1 | fn foo -> Int {
                  |        ^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_fallback_value_on_function_parameter() {
        accept(
            indoc! {"
                fn foo(x?: Int = 1) -> Int {
                  x
                }
            "},
            expect![[r#"
                fn foo(x?: Int = 1) -> Int {
                  x
                }
            "#]],
        );
    }

    #[test]
    fn rejects_optional_parameter_without_fallback_value() {
        reject(
            indoc! {"
                fn foo(x?: Int) -> Int {
                  x
                }
            "},
            expect![[r#"
                -- errors --
                error: Optional parameter 'x' requires a fallback value
                1 | fn foo(x?: Int) -> Int {
                  |        ^^
                -- ast --
                fn foo(x: Int) -> Int {
                  x
                }
            "#]],
        );
    }

    #[test]
    fn rejects_fallback_value_on_required_parameter() {
        reject(
            indoc! {"
                fn foo(x: Int = 1) -> Int {
                  x
                }
            "},
            expect![[r#"
                -- errors --
                error: Parameter 'x' has a fallback value and must be optional: write 'x?'
                1 | fn foo(x: Int = 1) -> Int {
                  |        ^
                -- ast --
                fn foo(x?: Int = 1) -> Int {
                  x
                }
            "#]],
        );
    }

    #[test]
    fn accepts_rest_param_on_function() {
        accept(
            indoc! {"
                fn Foo(class: String, ...rest: Omit[HtmlDivParams, \"class\", \"children\"]) -> Html {
                  <div class={class} ...rest></div>
                }
            "},
            expect![[r#"
                fn Foo(class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: class,
                      ...rest,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_param_on_page() {
        reject(
            indoc! {"
                page Foo(...rest: HtmlDivParams) {
                  fn body() -> Html {
                    <div></div>
                  }
                }
            "},
            expect![[r#"
                -- errors --
                error: Rest parameters are not allowed on pages
                1 | page Foo(...rest: HtmlDivParams) {
                  |          ^^^^^^^
                -- ast --
                page Foo() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_param_after_rest_param() {
        reject(
            indoc! {r#"
                fn Foo(...rest: Omit[HtmlDivParams, "class", "children"], class: String) -> Html {
                  <div ...rest></div>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Rest parameter must be the last parameter
                1 | fn Foo(...rest: Omit[HtmlDivParams, "class", "children"], class: String) -> Html {
                  |        ^^^^^^^
                -- ast --
                fn Foo(class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_as_a_function_body() {
        accept(
            indoc! {"
                fn card() -> Html {
                  <div>hello</div>
                }
            "},
            expect![[r#"
                fn card() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("hello"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_fragment_as_a_function_body() {
        accept(
            indoc! {"
                fn card() -> Html {
                  <></>
                }
            "},
            expect![[r#"
                fn card() -> Html {
                  fragment()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_in_an_interpolation() {
        accept(
            indoc! {"
                page Test() {
                  fn body() -> Html {
                    <div>{<span>hello</span>}</div>
                  }
                }
            "},
            expect![[r#"
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(element(
                          tag: "span",
                          attrs: [],
                          children: [
                            text("hello"),
                          ],
                        )),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_nested_through_two_interpolations() {
        accept(
            indoc! {"
                page Test() {
                  fn body() -> Html {
                    <div>{<span>{<b>hello</b>}</span>}</div>
                  }
                }
            "},
            expect![[r#"
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: [
                        interpolate(element(
                          tag: "span",
                          attrs: [],
                          children: [
                            interpolate(element(
                              tag: "b",
                              attrs: [],
                              children: [
                                text("hello"),
                              ],
                            )),
                          ],
                        )),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_as_a_call_argument() {
        accept(
            indoc! {"
                fn wrap(children: Html) -> Html {
                  <div>{children}</div>
                }

                fn card() -> Html {
                  wrap(<span>hello</span>)
                }
            "},
            expect![[r#"
                fn wrap(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(children),
                    ],
                  )
                }

                fn card() -> Html {
                  wrap(element(
                    tag: "span",
                    attrs: [],
                    children: [
                      text("hello"),
                    ],
                  ))
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_in_an_array_expression() {
        accept(
            indoc! {"
                fn cards() -> Array[Html] {
                  [<div>a</div>, <div>b</div>]
                }
            "},
            expect![[r#"
                fn cards() -> Array[Html] {
                  [element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("a"),
                    ],
                  ), element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("b"),
                    ],
                  )]
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_in_a_match_arm() {
        accept(
            indoc! {"
                fn badge(on: Bool) -> Html {
                  match on {
                    true => <b>yes</b>,
                    false => <i>no</i>,
                  }
                }
            "},
            expect![[r#"
                fn badge(on: Bool) -> Html {
                  match on {
                    true => element(
                      tag: "b",
                      attrs: [],
                      children: [
                        text("yes"),
                      ],
                    ),
                    false => element(
                      tag: "i",
                      attrs: [],
                      children: [
                        text("no"),
                      ],
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_as_a_function_attribute_value() {
        accept(
            indoc! {"
                fn Card(slot: Html) -> Html {
                  <div>{slot}</div>
                }

                page Test() {
                  fn body() -> Html {
                    <Card slot={<span>hello</span>}/>
                  }
                }
            "},
            expect![[r#"
                fn Card(slot: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      interpolate(slot),
                    ],
                  )
                }

                page Test() {
                  fn body() -> Html {
                    Card(
                      attrs: [
                        slot: element(
                          tag: "span",
                          attrs: [],
                          children: [
                            text("hello"),
                          ],
                        ),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_comment_before_markup_in_expression_position() {
        accept(
            indoc! {"
                fn card() -> Html {
                  // a note
                  <div>hello</div>
                }
            "},
            expect![[r#"
                fn card() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("hello"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_markup_comment_in_expression_position() {
        reject(
            indoc! {"
                fn card() -> Html {
                  <!-- a note -->
                  <div>hello</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: A markup comment can only appear in markup content: use // instead
                1 | fn card() -> Html {
                2 |   <!-- a note -->
                  |   ^^^^^^^^^^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_a_markup_comment_as_a_call_argument() {
        reject(
            indoc! {"
                fn card() -> Html {
                  wrap(<!-- a note -->)
                }
            "},
            expect![[r#"
                -- errors --
                error: A markup comment can only appear in markup content: use // instead
                1 | fn card() -> Html {
                2 |   wrap(<!-- a note -->)
                  |        ^^^^^^^^^^^^^^^
                -- ast --
                fn card() -> Html {
                  wrap()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_comparisons_in_expression_position() {
        accept(
            indoc! {"
                fn check(a: Int, b: Int, c: Int, d: Int) -> Bool {
                  a < b && c > d
                }

                fn at_most(a: Int, b: Int) -> Bool {
                  a <= b
                }
            "},
            expect![[r#"
                fn check(a: Int, b: Int, c: Int, d: Int) -> Bool {
                  and(lt(a, b), gt(c, d))
                }

                fn at_most(a: Int, b: Int) -> Bool {
                  lt_eq(a, b)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_second_root_in_expression_position() {
        reject(
            indoc! {"
                fn card() -> Html {
                  <div/><span/>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected token '>'
                1 | fn card() -> Html {
                2 |   <div/><span/>
                  |               ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_a_space_between_the_angle_and_the_tag_name() {
        reject(
            indoc! {"
                fn card() -> Html {
                  < div
                }
            "},
            expect![[r#"
                -- errors --
                error: Unterminated tag start
                1 | fn card() -> Html {
                2 |   < div
                  |   ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_an_unclosed_tag_in_expression_position() {
        reject(
            indoc! {"
                fn card() -> Html {
                  <div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unclosed <div>
                1 | fn card() -> Html {
                2 |   <div>
                  |    ^^^
                -- ast --
                fn card() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_newline_between_text_lines() {
        accept(
            indoc! {"
                fn Main() -> Html {
                  <p>
                    first line
                    second line
                  </p>
                }
            "},
            expect![[r#"
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: [
                      text("first line"),
                      newline(),
                      text("second line"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unexpected_token_inside_opening_tag() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                  <div class="a" @ id="b">hi</div>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Unexpected character: '@'
                1 | fn Main() -> Html {
                2 |   <div class="a" @ id="b">hi</div>
                  |                  ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: "a",
                      id: "b",
                    ],
                    children: [
                      text("hi"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_slash_inside_opening_tag() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                  <div / class="a">hi</div>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Unexpected character: '/'
                1 | fn Main() -> Html {
                2 |   <div / class="a">hi</div>
                  |        ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: "a",
                    ],
                    children: [
                      text("hi"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_opening_tag_ended_by_next_tag() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                  <div class="a" <span>hi</span>
                }
            "#},
            expect![[r#"
                -- errors --
                error: Unterminated opening tag
                1 | fn Main() -> Html {
                2 |   <div class="a" <span>hi</span>
                  |    ^^^

                error: Unclosed <div>
                1 | fn Main() -> Html {
                2 |   <div class="a" <span>hi</span>
                  |    ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: "a",
                    ],
                    children: [
                      element(
                        tag: "span",
                        attrs: [],
                        children: [
                          text("hi"),
                        ],
                      ),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unclosed_raw_text_element() {
        reject(
            indoc! {r#"
                fn Main() -> Html {
                  <script>alert(1)
            "#},
            expect![[r#"
                -- errors --
                error: <script> elements are not allowed
                1 | fn Main() -> Html {
                2 |   <script>alert(1)
                  |    ^^^^^^

                error: Unclosed <script>
                1 | fn Main() -> Html {
                2 |   <script>alert(1)
                  |    ^^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_unterminated_raw_text_opening_tag() {
        reject(
            "fn Main() -> Html {<style",
            expect![[r#"
                -- errors --
                error: Unterminated opening tag
                1 | fn Main() -> Html {<style
                  |                     ^^^^^

                error: <style> elements are not allowed
                1 | fn Main() -> Html {<style
                  |                     ^^^^^

                error: Unclosed <style>
                1 | fn Main() -> Html {<style
                  |                     ^^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_expression_on_html_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                  <div {x}>hi</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected expression on <div>: use attribute syntax instead (e.g. attr={value})
                1 | fn Main() -> Html {
                2 |   <div {x}>hi</div>
                  |        ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("hi"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_expression_on_function() {
        reject(
            indoc! {"
                fn Main() -> Html {
                  <Card {x} title=\"a\"/>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected expression on <Card>: use attribute syntax instead (e.g. attr={value})
                1 | fn Main() -> Html {
                2 |   <Card {x} title="a"/>
                  |         ^^^
                -- ast --
                fn Main() -> Html {
                  Card(
                    attrs: [
                      title: "a",
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_duplicate_expression_on_html_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                  <div {x} {y}>hi</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected expression on <div>: use attribute syntax instead (e.g. attr={value})
                1 | fn Main() -> Html {
                2 |   <div {x} {y}>hi</div>
                  |        ^^^

                error: Unexpected expression on <div>: use attribute syntax instead (e.g. attr={value})
                1 | fn Main() -> Html {
                2 |   <div {x} {y}>hi</div>
                  |            ^^^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("hi"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unparseable_expression_on_html_element() {
        reject(
            indoc! {"
                fn Main() -> Html {
                  <div {x +}>hi</div>
                }
            "},
            expect![[r#"
                -- errors --
                error: Unexpected expression on <div>: use attribute syntax instead (e.g. attr={value})
                1 | fn Main() -> Html {
                2 |   <div {x +}>hi</div>
                  |        ^

                error: Unexpected token '}'
                1 | fn Main() -> Html {
                2 |   <div {x +}>hi</div>
                  |            ^
                -- ast --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: [
                      text("hi"),
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_test_fn() {
        accept(
            indoc! {r#"
              test fn doubles() -> Tuple[] {
                let four = double(2);
                assert!(four > 3);
                assert_eq!(four, 4)
              }

              pub test fn is_positive(x: Int) -> Tuple[] {
                assert!(x > 0)
              }
            "#},
            expect![[r#"
                test fn doubles() -> Tuple[] {
                  let four = double(2);
                  assert!(gt(four, 3));
                  assert_eq!(four, 4)
                }

                pub test fn is_positive(x: Int) -> Tuple[] {
                  assert!(gt(x, 0))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_test_before_a_record_a_lambda_and_a_function_type() {
        reject(
            indoc! {r#"
              test record Item {
                label: String,
              }

              fn apply(check: test Fn[Int, Tuple[]]) -> Tuple[] {
                check(1)
              }

              fn checker() -> Tuple[] {
                let check = test |x: Int| assert!(x > 0);
                check(1)
              }
            "#},
            expect![[r#"
                -- errors --
                error: Expected token 'fn' but got 'record'
                 1 | test record Item {
                   |      ^^^^^^

                error: Expected type name but got 'test'
                 4 | 
                 5 | fn apply(check: test Fn[Int, Tuple[]]) -> Tuple[] {
                   |                 ^^^^

                error: Expected identifier but got 'Tuple'
                 4 | 
                 5 | fn apply(check: test Fn[Int, Tuple[]]) -> Tuple[] {
                   |                              ^^^^^

                error: Unexpected token 'test'
                 9 | fn checker() -> Tuple[] {
                10 |   let check = test |x: Int| assert!(x > 0);
                   |               ^^^^
                -- ast --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_test_as_a_name() {
        reject(
            indoc! {r#"
              fn double(test: Int) -> Int {
                test * 2
              }
            "#},
            expect![[r#"
                -- errors --
                error: Expected identifier but got 'test'
                1 | fn double(test: Int) -> Int {
                  |           ^^^^

                error: Unexpected token 'test'
                1 | fn double(test: Int) -> Int {
                2 |   test * 2
                  |   ^^^^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn accepts_impl_with_associated_functions() {
        accept(
            indoc! {r#"
              record Counter {
                count: Int,
              }

              impl Counter {
                pub fn new() -> Counter {
                  Counter::starting_at(n: 0)
                }

                fn starting_at(n: Int) -> Counter {
                  Counter {count: n}
                }

                fn show(counter: Counter) -> Html {
                  <p>{counter.count.to_string()}</p>
                }
              }
            "#},
            expect![[r#"
                record Counter {
                  count: Int,
                }

                impl Counter {
                  pub fn new() -> Counter {
                    Counter::starting_at(n: 0)
                  }
                  fn starting_at(n: Int) -> Counter {
                    Counter {count: n}
                  }
                  fn show(counter: Counter) -> Html {
                    element(
                      tag: "p",
                      attrs: [],
                      children: [
                        interpolate(counter.count.to_string()),
                      ],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_impl_with_type_parameters() {
        accept(
            indoc! {r#"
              impl[T] Array[T] {
                pub fn len(self) -> Int
              }

              impl[A, B] Tuple[A, B] {
                pub fn first(self) -> A
              }
            "#},
            expect![[r#"
                impl[T] Array[T] {
                  pub fn len(self) -> Int
                }

                impl[A, B] Tuple[A, B] {
                  pub fn first(self) -> A
                }
            "#]],
        );
    }

    #[test]
    fn accepts_functions_with_type_parameters() {
        accept(
            indoc! {r#"
              impl[T] Array[T] {
                pub fn map[U](self, f: Fn[T, U]) -> Array[U]
              }

              fn pair[A, B](first: A, second: B) -> Tuple[A, B] {
                (first, second)
              }
            "#},
            expect![[r#"
                impl[T] Array[T] {
                  pub fn map[U](self, f: Fn[T, U]) -> Array[U]
                }

                fn pair[A, B](first: A, second: B) -> Tuple[A, B] {
                  (first, second)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_type_parameters_with_a_bound() {
        accept(
            indoc! {r#"
              impl[T: Storable] Array[T] {
                pub fn keep[U: Storable](self, other: U) -> Array[T]
              }

              fn pair[A: Storable, B](first: A, second: B) -> Tuple[A, B] {
                (first, second)
              }
            "#},
            expect![[r#"
                impl[T: Storable] Array[T] {
                  pub fn keep[U: Storable](self, other: U) -> Array[T]
                }

                fn pair[A: Storable, B](first: A, second: B) -> Tuple[A, B] {
                  (first, second)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_type_parameter_with_an_unknown_or_missing_bound() {
        reject(
            indoc! {r#"
              fn first[T: Eq](value: T) -> T {
                value
              }

              fn second[T:](value: T) -> T {
                value
              }
            "#},
            expect![[r#"
                -- errors --
                error: Unknown bound 'Eq'
                1 | fn first[T: Eq](value: T) -> T {
                  |             ^^

                error: Expected identifier but got ']'
                4 | 
                5 | fn second[T:](value: T) -> T {
                  |             ^
                -- ast --
                fn first[T](value: T) -> T {
                  value
                }

                fn second(value: T) -> T {
                  value
                }
            "#]],
        );
    }

    #[test]
    fn rejects_function_type_parameter_that_is_not_a_type_name() {
        reject(
            indoc! {r#"
              fn first[a](value: Int) -> Int {
                value
              }
            "#},
            expect![[r#"
                -- errors --
                error: Type name must start with an uppercase letter
                1 | fn first[a](value: Int) -> Int {
                  |          ^
                -- ast --
                fn first(value: Int) -> Int {
                  value
                }
            "#]],
        );
    }

    #[test]
    fn rejects_impl_type_parameter_that_is_not_a_type_name() {
        reject(
            indoc! {r#"
              impl[t] Array[t] {
                pub fn len(self) -> Int
              }
            "#},
            expect![[r#"
                -- errors --
                error: Type name must start with an uppercase letter
                1 | impl[t] Array[t] {
                  |      ^

                error: Type name must start with an uppercase letter
                1 | impl[t] Array[t] {
                  |               ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_unclosed_impl_type_parameters() {
        reject(
            indoc! {r#"
              impl[T Array[T] {
                pub fn len(self) -> Int
              }
            "#},
            expect![[r#"
                -- errors --
                error: Expected token ',' but got 'Array'
                1 | impl[T Array[T] {
                  |        ^^^^^

                error: Expected type name but got '{'
                1 | impl[T Array[T] {
                  |                 ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_pub_on_impl() {
        reject(
            indoc! {r#"
              pub impl Counter {
                fn new() -> Int {
                  0
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: 'pub' is not allowed here
                1 | pub impl Counter {
                  | ^^^
                -- ast --
                impl Counter {
                  fn new() -> Int {
                    0
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_test_fn_in_impl() {
        reject(
            indoc! {r#"
              impl Counter {
                test fn starts_at_zero() -> Tuple[] {
                  assert!(true)
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: Test functions are not allowed in an impl block
                1 | impl Counter {
                2 |   test fn starts_at_zero() -> Tuple[] {
                  |   ^^^^
                -- ast --
                impl Counter {
                }
            "#]],
        );
    }

    #[test]
    fn rejects_pascal_case_associated_function() {
        reject(
            indoc! {r#"
              impl Counter {
                fn New() -> Int {
                  0
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: Associated function 'New' must be snake_case
                1 | impl Counter {
                2 |   fn New() -> Int {
                  |      ^^^
                -- ast --
                impl Counter {
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_parameter_on_associated_function() {
        reject(
            indoc! {r#"
              impl Counter {
                fn show(...rest: Omit[HtmlPParams, "children"]) -> Html {
                  <p ...rest></p>
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: Rest parameters are not allowed on associated functions
                1 | impl Counter {
                2 |   fn show(...rest: Omit[HtmlPParams, "children"]) -> Html {
                  |           ^^^^^^^
                -- ast --
                impl Counter {
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_in_impl() {
        reject(
            indoc! {r#"
              impl Counter {
                record Item {
                  label: String,
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: Expected a function declaration
                1 | impl Counter {
                2 |   record Item {
                  |   ^^^^^^

                error: Unexpected token '}'
                4 |   }
                5 | }
                  | ^
                -- ast --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_spread_in_associated_call() {
        reject(
            indoc! {r#"
              fn show(...rest: HtmlDivParams) -> Html {
                Counter::show(...rest)
              }
            "#},
            expect![[r#"
                -- errors --
                error: Spread is not allowed in a call of an associated function
                1 | fn show(...rest: HtmlDivParams) -> Html {
                2 |   Counter::show(...rest)
                  |                 ^^^^^^^
                -- ast --
                fn show(...rest: HtmlDivParams) -> Html {
                  Counter::show()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_methods_with_self() {
        accept(
            indoc! {r#"
              impl Counter {
                fn inc(self) -> Counter {
                  Counter {count: self.count + 1}
                }
                fn add(self, n: Int, step?: Int = 1) -> Counter {
                  Counter {count: self.count + n * step}
                }
              }

              fn twice(counter: Counter) -> Counter {
                counter.inc().add(1)
              }
            "#},
            expect![[r#"
                impl Counter {
                  fn inc(self) -> Counter {
                    Counter {count: add(self.count, 1)}
                  }
                  fn add(self, n: Int, step?: Int = 1) -> Counter {
                    Counter {count: add(self.count, mul(n, step))}
                  }
                }

                fn twice(counter: Counter) -> Counter {
                  counter.inc().add(1)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_functions_without_a_body() {
        accept(
            indoc! {r#"
              impl Int {
                pub fn to_string(self) -> String
                fn twice(self) -> Int {
                  self * 2
                }
                fn half(self) -> Int
              }

              fn total() -> Int

              fn show() -> Html
            "#},
            expect![[r#"
                impl Int {
                  pub fn to_string(self) -> String
                  fn twice(self) -> Int {
                    mul(self, 2)
                  }
                  fn half(self) -> Int
                }

                fn total() -> Int

                fn show() -> Html
            "#]],
        );
    }

    #[test]
    fn rejects_a_token_after_a_return_type_that_does_not_open_a_body() {
        reject(
            indoc! {r#"
              fn total() -> Int
                1 + 2
              }
            "#},
            expect![[r#"
                -- errors --
                error: Expected token '{' but got '1'
                1 | fn total() -> Int
                2 |   1 + 2
                  |   ^
                -- ast --
            "#]],
        );
    }

    #[test]
    fn rejects_self_on_a_top_level_function() {
        reject(
            indoc! {r#"
              fn count(self) -> Int {
                0
              }
            "#},
            expect![[r#"
                -- errors --
                error: 'self' is only allowed on functions in an impl block
                1 | fn count(self) -> Int {
                  |          ^^^^
                -- ast --
                fn count() -> Int {
                  0
                }
            "#]],
        );
    }

    #[test]
    fn rejects_self_that_is_not_the_first_parameter() {
        reject(
            indoc! {r#"
              impl Counter {
                fn add(n: Int, self) -> Int {
                  n
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: 'self' must be the first parameter
                1 | impl Counter {
                2 |   fn add(n: Int, self) -> Int {
                  |                  ^^^^
                -- ast --
                impl Counter {
                  fn add(n: Int) -> Int {
                    n
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_self_on_a_page() {
        reject(
            indoc! {r#"
              page Main(self) {
                fn body() -> Html {
                  <p></p>
                }
              }
            "#},
            expect![[r#"
                -- errors --
                error: 'self' is only allowed on functions in an impl block
                1 | page Main(self) {
                  |           ^^^^
                -- ast --
                page Main() {
                  fn body() -> Html {
                    element(
                      tag: "p",
                      attrs: [],
                      children: [],
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_self_as_a_let_binding() {
        reject(
            indoc! {r#"
              fn count() -> Int {
                let self = 1;
                self
              }
            "#},
            expect![[r#"
                -- errors --
                error: Expected identifier but got 'self'
                1 | fn count() -> Int {
                2 |   let self = 1;
                  |       ^^^^
                -- ast --
            "#]],
        );
    }
}
