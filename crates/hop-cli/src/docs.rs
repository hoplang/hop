use std::io::{self, Write};

const REFERENCE: &str = include_str!("../../../docs/reference.md");

pub fn execute() {
    let _ = print_reference(&mut io::stdout().lock());
}

fn print_reference(out: &mut impl Write) -> io::Result<()> {
    let mut lines = REFERENCE.lines().peekable();
    while let Some(line) = lines.next() {
        if line.starts_with("<a id=\"") && line.ends_with("</a>") {
            if lines.peek() == Some(&"") {
                lines.next();
            }
            continue;
        }
        writeln!(out, "{line}")?;
    }
    Ok(())
}
