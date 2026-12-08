use crate::document::{CheapString, DocumentCursor, DocumentRange};
use crate::hop::parsing::token::LangTokenPair;

use super::token::LangToken;
use super::tokenize_expr::{next, peek, peek2, peek3};
use crate::hop::parsing::parse_error::{Emit, ErrorEmitted, ParseError, ParseErrorKind};

/// The tokens that start a declaration, at which skipping over unexpected
/// tokens at the top level stops.
const DECLARATION_KEYWORDS: &[LangToken] = &[
    LangToken::Pub,
    LangToken::Import,
    LangToken::Record,
    LangToken::Enum,
    LangToken::Page,
    LangToken::Impl,
    LangToken::Fn,
];

const RIGHT_DELIMITERS: &[LangToken] = &[
    LangToken::RightParen,
    LangToken::RightBracket,
    LangToken::RightBrace,
];

/// Convert an int literal token's digits to an Int value, applying the
/// sign of an enclosing negation.
pub fn int_literal_value(digits: &str, negated: bool) -> Option<i32> {
    let magnitude: i64 = digits.parse().ok()?;
    i32::try_from(if negated { -magnitude } else { magnitude }).ok()
}

/// Consume the next token if it is `token`, returning its range.
pub fn next_if_eq(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    token: LangToken,
) -> Option<DocumentRange> {
    match peek(iter) {
        Some((t, _)) if t == token => {
            let (_, range) = next(iter, comments, errors)?;
            Some(range)
        }
        _ => None,
    }
}

/// Whether the next token starts a declaration. A `fn` followed by `(`
/// starts a function type instead.
pub fn at_declaration(iter: &DocumentCursor) -> bool {
    match peek(iter) {
        Some((LangToken::Fn, _)) => !matches!(peek2(iter), Some((LangToken::LeftParen, _))),
        Some((LangToken::Mut | LangToken::Render | LangToken::Test, _)) => {
            matches!(peek2(iter), Some((LangToken::Fn, _)))
                && !matches!(peek3(iter), Some((LangToken::LeftParen, _)))
        }
        Some((token, _)) => DECLARATION_KEYWORDS.contains(&token),
        None => false,
    }
}

/// Skip tokens until one that satisfies `stop`, or end of input. `stop`
/// sees the token and the cursor before it. Takes the proof that whatever
/// made the tokens unparseable was reported, and lexes into a discard
/// buffer, so that skipping reports nothing itself.
pub fn skip_to(
    iter: &mut DocumentCursor,
    _reported: ErrorEmitted,
    stop: impl Fn(&LangToken, &DocumentCursor) -> bool,
) {
    let mut comments = Vec::new();
    let mut errors = Vec::new();
    while let Some((token, _)) = peek(iter) {
        if stop(&token, iter) {
            break;
        }
        next(iter, &mut comments, &mut errors);
    }
}

/// Consume the next token if `map` accepts it, returning what it mapped to
/// along with the token's range.
pub fn next_if_map<T>(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    map: impl FnOnce(LangToken) -> Option<T>,
) -> Option<(T, DocumentRange)> {
    let (token, range) = peek(iter)?;
    let mapped = map(token)?;
    next(iter, comments, errors);
    Some((mapped, range))
}

pub fn expect_token(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    expected: &LangToken,
) -> Result<DocumentRange, ErrorEmitted> {
    if let Some(token_range) = next_if_eq(iter, comments, errors, expected.clone()) {
        return Ok(token_range);
    }
    Err(match peek(iter) {
        Some((actual, token_range)) => errors.emit(
            ParseErrorKind::ExpectedTokenButGot {
                expected: expected.clone(),
                actual,
            },
            token_range,
        ),
        None => errors.emit(
            ParseErrorKind::ExpectedTokenButGotEof {
                expected: expected.clone(),
            },
            iter.eof_range(),
        ),
    })
}
pub fn expect_right_delimiter(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    pair: LangTokenPair,
    left_delimiter_range: &DocumentRange,
) -> Result<DocumentRange, ErrorEmitted> {
    let expected = pair.right_delimiter();
    if let Some(actual_range) = next_if_eq(iter, comments, errors, expected.clone()) {
        return Ok(actual_range);
    }
    Err(match peek(iter) {
        Some((actual, actual_range)) => errors.emit(
            ParseErrorKind::ExpectedTokenButGot { expected, actual },
            actual_range,
        ),
        None => errors.emit(
            ParseErrorKind::UnmatchedToken {
                token: pair.left_delimiter(),
            },
            left_delimiter_range.clone(),
        ),
    })
}

pub fn expect_identifier(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
) -> Result<(CheapString, DocumentRange), ErrorEmitted> {
    match peek(iter) {
        Some((LangToken::Identifier(name), name_range)) => {
            next(iter, comments, errors);
            Ok((name, name_range))
        }
        Some((actual, actual_range)) => Err(errors.emit(
            ParseErrorKind::ExpectedIdentifierButGot { actual },
            actual_range,
        )),
        None => Err(errors.emit(ParseErrorKind::UnexpectedEof {}, iter.eof_range())),
    }
}

/// Parse one item after a left delimiter the caller has already consumed,
/// then the right delimiter that matches it. Returns the item with the range
/// from the left delimiter through the right.
pub fn parse_delimited<T, F>(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    pair: LangTokenPair,
    left_delimiter_range: &DocumentRange,
    parse: F,
) -> Result<(T, DocumentRange), ErrorEmitted>
where
    F: FnOnce(
        &mut DocumentCursor,
        &mut Vec<DocumentRange>,
        &mut Vec<ParseError>,
    ) -> Result<T, ErrorEmitted>,
{
    let delimited = parse(iter, comments, errors).and_then(|item| {
        let closing_range =
            expect_right_delimiter(iter, comments, errors, pair, left_delimiter_range)?;
        Ok((item, left_delimiter_range.clone().to(closing_range)))
    });
    if let Err(reported) = delimited {
        // Skip whatever could not be parsed, and the right delimiter with
        // it, so that the caller resumes after the delimited part.
        skip_to(iter, reported, |token, iter| {
            RIGHT_DELIMITERS.contains(token) || at_declaration(iter)
        });
        next_if_eq(iter, comments, errors, pair.right_delimiter());
    }
    delimited
}

/// Parse comma-separated items after a left delimiter the caller has already
/// consumed, then the right delimiter that matches it. Returns the items with
/// the range from the left delimiter through the right.
///
/// An item that fails to parse is dropped, and the tokens up to the next
/// comma are skipped with it. The list ends at any right delimiter, at any
/// declaration keyword, and at any token in `stops`, which names what may
/// follow the list, so that a missing right delimiter never swallows what
/// comes after.
pub fn parse_delimited_list<T, F>(
    iter: &mut DocumentCursor,
    comments: &mut Vec<DocumentRange>,
    errors: &mut Vec<ParseError>,
    pair: LangTokenPair,
    left_delimiter_range: &DocumentRange,
    stops: &[LangToken],
    mut parse: F,
) -> Result<(Vec<T>, DocumentRange), ErrorEmitted>
where
    F: FnMut(
        &mut DocumentCursor,
        &mut Vec<DocumentRange>,
        &mut Vec<ParseError>,
    ) -> Result<T, ErrorEmitted>,
{
    let ends_list = |token: &LangToken, iter: &DocumentCursor| {
        RIGHT_DELIMITERS.contains(token) || stops.contains(token) || at_declaration(iter)
    };
    let mut items = Vec::new();
    // The list ended on a token that cannot close it, and the failure that
    // got us there is already reported: propagate it rather than report the
    // stray token again here and in every list around this one.
    let mut failed_on_end = None;
    // Every pass either breaks or consumes at least one token: a comma, or
    // the unexpected token that stands where a comma should be.
    loop {
        if peek(iter).is_none_or(|(token, _)| ends_list(&token, iter)) {
            break;
        }
        let failed = match parse(iter, comments, errors) {
            Ok(item) => {
                items.push(item);
                None
            }
            Err(reported) => Some(reported),
        };
        if next_if_eq(iter, comments, errors, LangToken::Comma).is_some() {
            continue;
        }
        let Some((actual, actual_range)) = peek(iter) else {
            break;
        };
        if ends_list(&actual, iter) {
            failed_on_end = failed.filter(|_| actual != pair.right_delimiter());
            break;
        }
        // Unexpected token follows the item. The item reported it if it failed
        // on it, otherwise it is a missing separator.
        let reported = failed.unwrap_or_else(|| {
            errors.emit(
                ParseErrorKind::ExpectedTokenButGot {
                    expected: LangToken::Comma,
                    actual,
                },
                actual_range,
            )
        });
        skip_to(iter, reported, |token, iter| {
            *token == LangToken::Comma || ends_list(token, iter)
        });
        if next_if_eq(iter, comments, errors, LangToken::Comma).is_some() {
            continue;
        }
        // Skipping stopped on a token that ends the list rather than on a
        // comma.
        if peek(iter).is_some_and(|(token, _)| token != pair.right_delimiter()) {
            failed_on_end = Some(reported);
        }
        break;
    }
    if let Some(reported) = failed_on_end {
        return Err(reported);
    }
    let closing_range = expect_right_delimiter(iter, comments, errors, pair, left_delimiter_range)?;
    Ok((items, left_delimiter_range.clone().to(closing_range)))
}
