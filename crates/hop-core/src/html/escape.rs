use std::fmt;

/// Escape HTML special characters to prevent XSS
/// Converts &, <, >, " and carriage return to character references
pub fn write_escaped_html(text: &str, output: &mut impl fmt::Write) -> fmt::Result {
    for c in text.chars() {
        match c {
            '&' => output.write_str("&amp;")?,
            '<' => output.write_str("&lt;")?,
            '>' => output.write_str("&gt;")?,
            '"' => output.write_str("&quot;")?,
            '\r' => output.write_str("&#13;")?,
            c => output.write_char(c)?,
        }
    }
    Ok(())
}
