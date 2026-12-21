use std::rc::Rc;

use crate::ir::runtime::value::Value;
use crate::symbols::field_name::FieldName;

pub fn equals(a: &Value<'_>, b: &Value<'_>) -> bool {
    fn all(a: &[Value<'_>], b: &[Value<'_>]) -> bool {
        a.len() == b.len() && a.iter().zip(b).all(|(a, b)| equals(a, b))
    }
    fn fields(a: &[(FieldName, Value<'_>)], b: &[(FieldName, Value<'_>)]) -> bool {
        a.len() == b.len() && a.iter().zip(b).all(|((_, a), (_, b))| equals(a, b))
    }
    match (a, b) {
        (Value::Html(_) | Value::Closure(_) | Value::Float(_), _)
        | (_, Value::Html(_) | Value::Closure(_) | Value::Float(_)) => {
            panic!("equals compares equatable data, not {a:?} and {b:?}")
        }
        (Value::String(a), Value::String(b)) => a == b,
        (Value::Bool(a), Value::Bool(b)) => a == b,
        (Value::Int(a), Value::Int(b)) => a == b,
        (Value::Array(a), Value::Array(b)) => Rc::ptr_eq(a, b) || all(a, b),
        (Value::Tuple(a), Value::Tuple(b)) => Rc::ptr_eq(a, b) || all(a, b),
        (Value::Record(a), Value::Record(b)) => Rc::ptr_eq(a, b) || fields(a, b),
        (Value::Option(Some(a)), Value::Option(Some(b))) => Rc::ptr_eq(a, b) || equals(a, b),
        (Value::Option(None), Value::Option(None)) => true,
        (Value::Enum(a_name, a), Value::Enum(b_name, b)) => {
            a_name == b_name && (Rc::ptr_eq(a, b) || fields(a, b))
        }
        _ => false,
    }
}

pub fn int_divide(left: i32, right: i32) -> i32 {
    match right {
        0 => 0,
        _ => match left.wrapping_rem(right) {
            r if r != 0 && (r < 0) != (right < 0) => left.wrapping_div(right) - 1,
            _ => left.wrapping_div(right),
        },
    }
}

pub fn int_remainder(left: i32, right: i32) -> i32 {
    match right {
        0 => left,
        _ => match left.wrapping_rem(right) {
            r if r != 0 && (r < 0) != (right < 0) => r + right,
            r => r,
        },
    }
}

pub fn float_to_int(value: f64) -> i32 {
    value as i32
}

pub fn string_length(string: &str) -> i32 {
    string.chars().count() as i32
}

pub fn string_slice(string: &str, start: i32, end: i32) -> &str {
    let start = start.max(0) as usize;
    let end = (end.max(0) as usize).max(start);
    let from = string
        .char_indices()
        .nth(start)
        .map_or(string.len(), |(offset, _)| offset);
    let until = string[from..]
        .char_indices()
        .nth(end - start)
        .map_or(string.len(), |(offset, _)| from + offset);
    &string[from..until]
}

pub fn string_encode_uri_component(string: &str) -> String {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";
    let mut encoded = String::with_capacity(string.len());
    for byte in string.bytes() {
        match byte {
            b'A'..=b'Z' | b'a'..=b'z' | b'0'..=b'9' | b'-' | b'.' | b'_' | b'~' => {
                encoded.push(char::from(byte));
            }
            _ => {
                encoded.push('%');
                encoded.push(char::from(HEX[usize::from(byte >> 4)]));
                encoded.push(char::from(HEX[usize::from(byte & 0xF)]));
            }
        }
    }
    encoded
}

pub const BLOCKED_URL: &str = "about:invalid#unsafe-url";

pub fn url_filter(url: &str) -> &str {
    let mut chars = url
        .chars()
        .skip_while(|c| *c <= ' ')
        .filter(|c| !matches!(c, '\t' | '\n' | '\r'));
    let javascript = "javascript:".chars().all(|expected| {
        chars
            .next()
            .is_some_and(|c| c.to_ascii_lowercase() == expected)
    });
    match javascript {
        true => BLOCKED_URL,
        false => url,
    }
}

pub fn array_get<T>(array: &[T], index: i32) -> Option<&T> {
    usize::try_from(index)
        .ok()
        .and_then(|index| array.get(index))
}

pub fn array_slice<T>(array: &[T], start: i32, end: i32) -> &[T] {
    let start = (start.max(0) as usize).min(array.len());
    let end = (end.max(0) as usize).clamp(start, array.len());
    &array[start..end]
}

#[cfg(test)]
mod tests {
    use super::{BLOCKED_URL, string_encode_uri_component, url_filter};

    #[test]
    fn encodes_every_byte_outside_the_unreserved_set() {
        for (string, expected) in [
            ("", ""),
            ("AZaz09-._~", "AZaz09-._~"),
            ("A B", "A%20B"),
            ("!'()*", "%21%27%28%29%2A"),
            ("a=1&b=2/?#", "a%3D1%26b%3D2%2F%3F%23"),
            ("%", "%25"),
            ("\u{0}\u{7F}", "%00%7F"),
            ("é", "%C3%A9"),
            ("😀", "%F0%9F%98%80"),
        ] {
            assert_eq!(
                string_encode_uri_component(string),
                expected,
                "string_encode_uri_component({string:?})"
            );
        }
    }

    #[test]
    fn blocks_javascript_urls_as_the_browser_reads_them() {
        for (url, blocked) in [
            ("javascript:alert(1)", true),
            ("JaVaScRiPt:alert(1)", true),
            ("\u{0}javascript:alert(1)", true),
            ("\u{1f}javascript:alert(1)", true),
            (" \t\n javascript:alert(1)", true),
            ("java\tscript:alert(1)", true),
            ("java\nscript:alert(1)", true),
            ("j\ra\tv\na\rs\tc\nr\ri\tp\nt\r:alert(1)", true),
            ("javascript\t:alert(1)", true),
            ("javascript:", true),
            ("javascript://%0Aalert(1)", true),
            ("javascript", false),
            ("javascript\u{0}:alert(1)", false),
            ("java script:alert(1)", false),
            ("\u{a0}javascript:alert(1)", false),
            ("javaſcript:alert(1)", false),
            ("javascripţ:alert(1)", false),
            ("javascript&colon;alert(1)", false),
            ("/javascript:alert(1)", false),
            ("./javascript:alert(1)", false),
            ("data:text/html,<script>alert(1)</script>", false),
            ("vbscript:msgbox(1)", false),
            ("https://a.example/", false),
            ("", false),
        ] {
            let expected = match blocked {
                true => BLOCKED_URL,
                false => url,
            };
            assert_eq!(url_filter(url), expected, "url_filter({url:?})");
        }
    }
}
