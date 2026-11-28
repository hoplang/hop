/// Escape HTML special characters to prevent XSS
/// Converts &, <, >, " and carriage return to character references
pub fn write_escaped_html(text: &str, output: &mut String) {
    for c in text.chars() {
        match c {
            '&' => output.push_str("&amp;"),
            '<' => output.push_str("&lt;"),
            '>' => output.push_str("&gt;"),
            '"' => output.push_str("&quot;"),
            '\r' => output.push_str("&#13;"),
            _ => output.push(c),
        }
    }
}
