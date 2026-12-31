use std::fmt::Write as _;

use crate::ir::runtime::value::Value;
use crate::symbols::field_name::FieldName;
use crate::symbols::type_name::TypeName;

pub fn write_encoded_string(s: &str, out: &mut String) {
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\u{8}' => out.push_str("\\b"),
            '\u{c}' => out.push_str("\\f"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            '<' => out.push_str("\\u003c"),
            '>' => out.push_str("\\u003e"),
            c if c < ' ' => write!(out, "\\u{:04x}", c as u32).unwrap(),
            c => out.push(c),
        }
    }
    out.push('"');
}

fn write_encoded_float(f: f64, out: &mut String) {
    let bits = if f.is_nan() {
        0x7ff8000000000000
    } else {
        f.to_bits()
    };
    out.push('"');
    write!(out, "{bits:016x}").unwrap();
    out.push('"');
}

pub fn write_encoded(value: &Value<'_>, out: &mut String) {
    let fields = |out: &mut String, tag: Option<&TypeName>, fields: &[(FieldName, Value<'_>)]| {
        out.push('{');
        if let Some(tag) = tag {
            out.push_str("\"_tag\":\"");
            out.push_str(tag.as_str());
            out.push('"');
        }
        for (index, (name, value)) in fields.iter().enumerate() {
            if index > 0 || tag.is_some() {
                out.push(',');
            }
            out.push('"');
            out.push_str(name.as_str());
            out.push_str("\":");
            write_encoded(value, out);
        }
        out.push('}');
    };
    let elements = |out: &mut String, elements: &mut dyn Iterator<Item = &Value<'_>>| {
        out.push('[');
        for (index, element) in elements.enumerate() {
            if index > 0 {
                out.push(',');
            }
            write_encoded(element, out);
        }
        out.push(']');
    };
    match value {
        Value::String(string) => write_encoded_string(string, out),
        Value::Bool(bool) => out.push_str(if *bool { "true" } else { "false" }),
        Value::Int(int) => write!(out, "{int}").unwrap(),
        Value::Float(float) => write_encoded_float(*float, out),
        Value::Array(array) => elements(out, &mut array.iter()),
        Value::Tuple(tuple) => elements(out, &mut tuple.iter()),
        Value::Record(record) => fields(out, None, record),
        Value::Enum(variant, variant_fields) => fields(out, Some(variant), variant_fields),
        Value::Option(None) => out.push_str("{\"_tag\":\"None\"}"),
        Value::Option(Some(inner)) => {
            out.push_str("{\"_tag\":\"Some\",\"value\":");
            write_encoded(inner, out);
            out.push('}');
        }
        Value::Html(_) | Value::Closure(_) => unreachable!("only data has a wire encoding"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn encoded_string(s: &str) -> String {
        let mut out = String::new();
        write_encoded_string(s, &mut out);
        out
    }

    fn encoded_float(f: f64) -> String {
        let mut out = String::new();
        write_encoded_float(f, &mut out);
        out
    }

    #[test]
    fn encoded_strings_cannot_close_a_script_or_a_comment() {
        assert_eq!(encoded_string("</script>"), r#""\u003c/script\u003e""#);
        assert_eq!(encoded_string("<!--"), r#""\u003c!--""#);
        assert_eq!(encoded_string("-->"), r#""--\u003e""#);
        assert_eq!(encoded_string("--!>"), r#""--!\u003e""#);
    }

    #[test]
    fn encoded_strings_escape_quotes_backslashes_and_control_characters() {
        assert_eq!(encoded_string("\"\\"), r#""\"\\""#);
        assert_eq!(encoded_string("\n\r\t\u{8}\u{c}"), r#""\n\r\t\b\f""#);
        assert_eq!(encoded_string("\u{1}\u{1f}"), r#""\u0001\u001f""#);
    }

    #[test]
    fn encoded_floats_keep_their_bits() {
        assert_eq!(encoded_float(0.1), r#""3fb999999999999a""#);
        assert_eq!(encoded_float(-0.0), r#""8000000000000000""#);
        assert_eq!(encoded_float(f64::INFINITY), r#""7ff0000000000000""#);
    }

    #[test]
    fn every_nan_is_encoded_as_the_canonical_nan() {
        assert_eq!(encoded_float(f64::NAN), r#""7ff8000000000000""#);
        assert_eq!(encoded_float(-f64::NAN), r#""7ff8000000000000""#);
        assert_eq!(
            encoded_float(f64::from_bits(0x7ff0000000000001)),
            r#""7ff8000000000000""#
        );
    }
}
