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
                .filter(|code| !(0x80..=0x9F).contains(code))
                .and_then(char::from_u32)
                .filter(|&c| c != '\0');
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
    use super::*;
    use crate::document::DocumentCursor;
    use crate::document_id::DocumentId;
    use crate::root_contained_file_path::RootContainedFilePath;
    use expect_test::{Expect, expect};
    use html5ever::tendril::TendrilSink;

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

    fn check(text: &str, expected: Expect) {
        let (decoded, invalid) = decode(text);
        let mut out = format!("{decoded:?}\n");
        for reference in invalid {
            out.push_str(&format!("invalid: {reference}\n"));
        }
        expected.assert_eq(&out);
    }

    fn parse_text(markup: &str) -> String {
        let dom = html5ever::parse_fragment(
            markup5ever_rcdom::RcDom::default(),
            Default::default(),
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
        text
    }

    #[test]
    fn fuzz_decodes_text_as_an_html_parser_reads_it() {
        const PIECES: &[&str] = &[
            "&", "#", "x", "X", ";", " ", "a", "f", "0", "1", "3", "9", "amp", "lt", "not",
            "notin", "copy", "acE", "AMP", "T", "1F600", "80", "D800",
        ];
        arbtest::arbtest(|u| {
            let len = u.int_in_range(0..=12)?;
            let mut text = String::new();
            for _ in 0..len {
                text.push_str(u.choose(PIECES)?);
            }
            let (decoded, invalid) = decode(&text);
            if invalid.is_empty() {
                assert_eq!(decoded, parse_text(&text), "the text is {text:?}");
            }
            Ok(())
        });
    }

    #[test]
    fn decodes_named_references() {
        check(
            "a &amp; b",
            expect![[r#"
            "a & b"
        "#]],
        );
        check(
            "&lt;b&gt;",
            expect![[r#"
            "<b>"
        "#]],
        );
        check(
            "&nbsp;",
            expect![[r#"
            "\u{a0}"
        "#]],
        );
        check(
            "&acE;",
            expect![[r#"
            "∾\u{333}"
        "#]],
        );
    }

    #[test]
    fn decodes_numeric_references() {
        check(
            "&#38;&#x26;&#X26;",
            expect![[r#"
            "&&&"
        "#]],
        );
        check(
            "a&#13;b",
            expect![[r#"
            "a\rb"
        "#]],
        );
        check(
            "&#x1F600;",
            expect![[r#"
            "😀"
        "#]],
        );
    }

    #[test]
    fn keeps_an_ampersand_that_starts_no_reference() {
        check(
            "a & b",
            expect![[r#"
            "a & b"
        "#]],
        );
        check(
            "AT&T",
            expect![[r#"
            "AT&T"
        "#]],
        );
        check(
            "&",
            expect![[r#"
            "&"
        "#]],
        );
        check(
            "&&",
            expect![[r#"
            "&&"
        "#]],
        );
    }

    #[test]
    fn rejects_an_unknown_name() {
        check(
            "&foo; &notit;",
            expect![[r#"
            "&foo; &notit;"
            invalid: &foo;
            invalid: &notit;
        "#]],
        );
    }

    #[test]
    fn rejects_a_reference_without_a_semicolon() {
        check(
            "&amp &copy2026 &#38 &#x26",
            expect![[r#"
            "&amp &copy2026 &#38 &#x26"
            invalid: &amp
            invalid: &copy2026
            invalid: &#38
            invalid: &#x26
        "#]],
        );
    }

    #[test]
    fn rejects_a_number_that_is_no_character() {
        check(
            "&#; &#x; &#0; &#xD800; &#x110000; &#128; &#99999999999;",
            expect![[r#"
            "&#; &#x; &#0; &#xD800; &#x110000; &#128; &#99999999999;"
            invalid: &#;
            invalid: &#x;
            invalid: &#0;
            invalid: &#xD800;
            invalid: &#x110000;
            invalid: &#128;
            invalid: &#99999999999;
        "#]],
        );
    }
}
