use web_atoms::NAMED_ENTITIES;

use crate::document::{CheapString, DocumentRange};

enum Reference {
    Literal,
    Decoded { chars: Vec<char>, end: usize },
    Invalid { end: usize },
}

pub fn decode_character_references(
    range: &DocumentRange,
    on_invalid_reference: &mut impl FnMut(DocumentRange),
) -> CheapString {
    if !range.as_str().contains('&') {
        return range.to_cheap_string();
    }
    let chars: Vec<DocumentRange> = range.cursor().collect();
    let mut text = String::with_capacity(range.as_str().len());
    let mut index = 0;
    while index < chars.len() {
        if chars[index].ch() != '&' {
            text.push(chars[index].ch());
            index += 1;
            continue;
        }
        match reference(&chars, index) {
            Reference::Literal => {
                text.push('&');
                index += 1;
            }
            Reference::Decoded { chars, end } => {
                text.extend(chars);
                index = end;
            }
            Reference::Invalid { end } => {
                on_invalid_reference(chars[index].clone().to(chars[end - 1].clone()));
                text.push_str(chars[index].clone().to(chars[end - 1].clone()).as_str());
                index = end;
            }
        }
    }
    CheapString::new(text)
}

fn reference(chars: &[DocumentRange], ampersand: usize) -> Reference {
    let ch = |index: usize| chars.get(index).map(DocumentRange::ch);
    match ch(ampersand + 1) {
        Some('#') => {
            let mut end = ampersand + 2;
            let radix = if matches!(ch(end), Some('x' | 'X')) {
                end += 1;
                16
            } else {
                10
            };
            let digits = end;
            while ch(end).is_some_and(|c| c.is_digit(radix)) {
                end += 1;
            }
            if end == digits || ch(end) != Some(';') {
                let end = end + usize::from(ch(end) == Some(';'));
                return Reference::Invalid { end };
            }
            let digits: String = chars[digits..end].iter().map(DocumentRange::ch).collect();
            let decoded = u32::from_str_radix(&digits, radix)
                .ok()
                .and_then(char::from_u32)
                .filter(|&c| !c.is_control() || matches!(c, '\t' | '\n' | '\x0C'))
                .filter(|&c| {
                    !('\u{FDD0}'..='\u{FDEF}').contains(&c) && c as u32 & 0xFFFE != 0xFFFE
                });
            match decoded {
                Some(c) => Reference::Decoded {
                    chars: vec![c],
                    end: end + 1,
                },
                None => Reference::Invalid { end: end + 1 },
            }
        }
        Some(c) if c.is_ascii_alphanumeric() => {
            let mut end = ampersand + 1;
            while ch(end).is_some_and(|c| c.is_ascii_alphanumeric()) {
                end += 1;
            }
            let name: String = chars[ampersand + 1..end]
                .iter()
                .map(DocumentRange::ch)
                .collect();
            let entity = |key: &str| {
                NAMED_ENTITIES
                    .get(key)
                    .filter(|(first, _)| *first != 0)
                    .map(|&(first, second)| {
                        [first, second]
                            .into_iter()
                            .filter(|&code| code != 0)
                            .map(|code| char::from_u32(code).unwrap())
                            .collect()
                    })
            };
            if ch(end) == Some(';') {
                match entity(&format!("{name};")) {
                    Some(chars) => Reference::Decoded {
                        chars,
                        end: end + 1,
                    },
                    None => Reference::Invalid { end: end + 1 },
                }
            } else if (1..=name.len()).any(|len| entity(&name[..len]).is_some()) {
                Reference::Invalid { end }
            } else {
                Reference::Literal
            }
        }
        _ => Reference::Literal,
    }
}

#[cfg(test)]
mod tests {
    use std::fmt::Write as _;

    use super::*;
    use crate::document::DocumentCursor;
    use crate::document_id::DocumentId;
    use expect_test::{Expect, expect};
    use html5ever::tendril::TendrilSink;
    use rooted_paths::RootContainedFilePath;

    fn decode(text: &str) -> (String, Vec<String>) {
        let cursor = DocumentCursor::new(
            DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap()),
            text.to_string(),
        );
        let Some(range) = cursor.collect::<Option<DocumentRange>>() else {
            return (String::new(), Vec::new());
        };
        let mut invalid = Vec::new();
        let decoded = decode_character_references(&range, &mut |range| {
            invalid.push(range.as_str().to_string());
        });
        (decoded.as_str().to_string(), invalid)
    }

    fn check(text: &str) -> Result<String, String> {
        let (decoded, invalid) = decode(text);
        if invalid.is_empty() {
            Ok(format!("{decoded:?}"))
        } else {
            let mut out = String::new();
            for reference in &invalid {
                writeln!(out, "{reference}").unwrap();
            }
            Err(out)
        }
    }

    fn accept(text: &str, expected: Expect) {
        match check(text) {
            Ok(decoded) => expected.assert_eq(&decoded),
            Err(invalid) => panic!("expected text to decode, got invalid references:\n{invalid}"),
        }
    }

    fn reject(text: &str, expected: Expect) {
        match check(text) {
            Ok(decoded) => panic!("expected an invalid reference, but text decoded to: {decoded}"),
            Err(invalid) => expected.assert_eq(&invalid),
        }
    }

    fn parse_text(markup: &str) -> (String, Vec<String>) {
        let dom = html5ever::parse_fragment(
            markup5ever_rcdom::RcDom::default(),
            html5ever::ParseOpts {
                tokenizer: html5ever::tokenizer::TokenizerOpts {
                    exact_errors: true,
                    ..Default::default()
                },
                ..Default::default()
            },
            html5ever::QualName::new(None, html5ever::ns!(html), html5ever::local_name!("body")),
            Vec::new(),
            false,
        )
        .one(markup);
        let html = &dom.document.children.borrow()[0];
        let mut text = String::new();
        for child in html.children.borrow().iter() {
            match &child.data {
                markup5ever_rcdom::NodeData::Text { contents } => {
                    text.push_str(&contents.borrow());
                }
                data => panic!("{markup:?} parses to {data:?}"),
            }
        }
        let errors = dom.errors.borrow().iter().map(|e| e.to_string()).collect();
        (text, errors)
    }

    #[test]
    fn fuzz_decodes_text_as_an_html_parser_reads_it() {
        const PIECES: &[&str] = &["&", "#", "x", "X", " ", "a", "f", "9", "T"];
        const NAMES: &[&str] = &[
            "amp", "AMP", "lt", "nbsp", "acE", "not", "notin", "notit", "copy", "foo", "a",
        ];
        const NUMBERS: &[u64] = &[
            0x0, 0x1, 0x9, 0xA, 0xC, 0xD, 0x20, 0x26, 0x7F, 0x80, 0x81, 0x9D, 0x9F, 0xA0, 0xD800,
            0xDFFF, 0xFDD0, 0xFDEF, 0xFFFE, 0xFFFF, 0x1FFFE, 0x1F600, 0x10FFFF, 0x110000,
            0xFFFFFFFF, 9999999999,
        ];
        arbtest::arbtest(|u| {
            let mut text = String::new();
            for _ in 0..u.int_in_range(0..=6)? {
                match u.int_in_range(0..=2)? {
                    0 => text.push_str(u.choose(PIECES)?),
                    1 => {
                        text.push('&');
                        text.push_str(u.choose(NAMES)?);
                    }
                    _ => {
                        let number = if u.arbitrary()? {
                            *u.choose(NUMBERS)?
                        } else {
                            u.int_in_range(0..=0x10FFFF)?
                        };
                        match u.int_in_range(0..=3)? {
                            0 => write!(text, "&#{number}").unwrap(),
                            1 => write!(text, "&#00{number}").unwrap(),
                            2 => write!(text, "&#x{number:x}").unwrap(),
                            _ => write!(text, "&#X{number:X}").unwrap(),
                        }
                    }
                }
                if u.arbitrary()? {
                    text.push(';');
                }
            }
            let (decoded, invalid) = decode(&text);
            let (parsed, errors) = parse_text(&text);
            assert_eq!(
                invalid.is_empty(),
                errors.is_empty(),
                "the text is {text:?}, hop rejects {invalid:?}, html5ever reports {errors:?}"
            );
            if invalid.is_empty() {
                assert_eq!(decoded, parsed, "the text is {text:?}");
            }
            Ok(())
        });
    }

    #[test]
    fn accepts_named_reference() {
        accept("a &amp; b", expect![[r#""a & b""#]]);
    }

    #[test]
    fn accepts_adjacent_named_references() {
        accept("&lt;b&gt;", expect![[r#""<b>""#]]);
    }

    #[test]
    fn accepts_named_reference_to_non_ascii_character() {
        accept("&nbsp;", expect![[r#""\u{a0}""#]]);
    }

    #[test]
    fn accepts_named_reference_to_two_code_points() {
        accept("&acE;", expect![[r#""∾\u{333}""#]]);
    }

    #[test]
    fn accepts_decimal_reference() {
        accept("&#38;", expect![[r#""&""#]]);
    }

    #[test]
    fn accepts_hex_reference() {
        accept("&#x26;", expect![[r#""&""#]]);
    }

    #[test]
    fn accepts_hex_reference_with_uppercase_x() {
        accept("&#X26;", expect![[r#""&""#]]);
    }

    #[test]
    fn accepts_reference_outside_basic_multilingual_plane() {
        accept("&#x1F600;", expect![[r#""😀""#]]);
    }

    #[test]
    fn accepts_reference_to_tab() {
        accept("&#9;", expect![[r#""\t""#]]);
    }

    #[test]
    fn accepts_reference_to_line_feed() {
        accept("&#10;", expect![[r#""\n""#]]);
    }

    #[test]
    fn accepts_reference_to_form_feed() {
        accept("&#12;", expect![[r#""\u{c}""#]]);
    }

    #[test]
    fn accepts_ampersand_followed_by_space() {
        accept("a & b", expect![[r#""a & b""#]]);
    }

    #[test]
    fn accepts_ampersand_inside_word() {
        accept("AT&T", expect![[r#""AT&T""#]]);
    }

    #[test]
    fn accepts_lone_ampersand() {
        accept("&", expect![[r#""&""#]]);
    }

    #[test]
    fn accepts_two_ampersands() {
        accept("&&", expect![[r#""&&""#]]);
    }

    #[test]
    fn rejects_each_invalid_reference() {
        reject(
            "&foo; &#0;",
            expect![[r#"
                &foo;
                &#0;
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_name() {
        reject(
            "&foo;",
            expect![[r#"
                &foo;
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_name_starting_with_known_name() {
        reject(
            "&notit;",
            expect![[r#"
                &notit;
            "#]],
        );
    }

    #[test]
    fn rejects_named_reference_without_semicolon() {
        reject(
            "&amp",
            expect![[r#"
                &amp
            "#]],
        );
    }

    #[test]
    fn rejects_named_reference_followed_by_digits() {
        reject(
            "&copy2026",
            expect![[r#"
                &copy2026
            "#]],
        );
    }

    #[test]
    fn rejects_decimal_reference_without_semicolon() {
        reject(
            "&#38",
            expect![[r#"
                &#38
            "#]],
        );
    }

    #[test]
    fn rejects_hex_reference_without_semicolon() {
        reject(
            "&#x26",
            expect![[r#"
                &#x26
            "#]],
        );
    }

    #[test]
    fn rejects_decimal_reference_without_digits() {
        reject(
            "&#;",
            expect![[r#"
                &#;
            "#]],
        );
    }

    #[test]
    fn rejects_hex_reference_without_digits() {
        reject(
            "&#x;",
            expect![[r#"
                &#x;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_null() {
        reject(
            "&#0;",
            expect![[r#"
                &#0;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_surrogate() {
        reject(
            "&#xD800;",
            expect![[r#"
                &#xD800;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_beyond_unicode() {
        reject(
            "&#x110000;",
            expect![[r#"
                &#x110000;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_overflowing_u32() {
        reject(
            "&#99999999999;",
            expect![[r#"
                &#99999999999;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_c1_control() {
        reject(
            "&#128;",
            expect![[r#"
                &#128;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_c1_control_without_windows_1252_mapping() {
        reject(
            "&#x9D;",
            expect![[r#"
                &#x9D;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_carriage_return() {
        reject(
            "&#13;",
            expect![[r#"
                &#13;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_c0_control() {
        reject(
            "&#1;",
            expect![[r#"
                &#1;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_delete() {
        reject(
            "&#x7F;",
            expect![[r#"
                &#x7F;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_noncharacter_block() {
        reject(
            "&#xFDD0;",
            expect![[r#"
                &#xFDD0;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_noncharacter_at_end_of_plane() {
        reject(
            "&#xFFFE;",
            expect![[r#"
                &#xFFFE;
            "#]],
        );
    }

    #[test]
    fn rejects_reference_to_last_code_point() {
        reject(
            "&#x10FFFF;",
            expect![[r#"
                &#x10FFFF;
            "#]],
        );
    }
}
