//! Renders source text annotated with messages, in the style of compiler diagnostics.

use std::cmp;
use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::ops::Range;

use unicode_width::UnicodeWidthChar as _;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
}

/// A message attached to a byte range of a source text.
#[derive(Debug, Clone)]
pub struct Annotation<'a> {
    /// Names the source, for example a file path. Annotations with the same
    /// label are rendered together and are assumed to share `source`.
    pub label: &'a str,
    /// The full text that `span` indexes into.
    pub source: &'a str,
    /// Byte offsets into `source`, on char boundaries. An empty span marks a
    /// position between two characters and is drawn as a single caret.
    pub span: Range<usize>,
    pub message: &'a str,
    pub severity: Severity,
}

struct OwnedAnnotation {
    span: Range<usize>,
    message: String,
    severity: Severity,
}

struct Source {
    text: String,
    annotations: Vec<OwnedAnnotation>,
}

pub struct Annotator {
    show_line_numbers: bool,
    show_location: bool,
    show_severity_label: bool,
    lines_before: usize,
    lines_after: usize,
    underline_char: char,
    tab_width: usize,

    sources: BTreeMap<String, Source>,
}

impl Annotator {
    pub fn new() -> Self {
        Self {
            show_line_numbers: true,
            show_location: false,
            show_severity_label: false,
            lines_before: 0,
            lines_after: 0,
            underline_char: '^',
            tab_width: 4,
            sources: BTreeMap::new(),
        }
    }

    pub fn with_severity_label(mut self) -> Self {
        self.show_severity_label = true;
        self
    }

    pub fn with_lines_before(mut self, n: usize) -> Self {
        self.lines_before = n;
        self
    }

    pub fn with_lines_after(mut self, n: usize) -> Self {
        self.lines_after = n;
        self
    }

    pub fn with_location(mut self) -> Self {
        self.show_location = true;
        self
    }

    pub fn without_location(mut self) -> Self {
        self.show_location = false;
        self
    }

    pub fn without_line_numbers(mut self) -> Self {
        self.show_line_numbers = false;
        self
    }

    pub fn annotate<'a>(
        &mut self,
        annotations: impl IntoIterator<Item = Annotation<'a>>,
    ) -> &mut Self {
        for annotation in annotations {
            assert!(
                annotation.source.is_char_boundary(annotation.span.start)
                    && annotation.source.is_char_boundary(annotation.span.end)
                    && annotation.span.start <= annotation.span.end,
                "span {:?} is not a valid range of the source for {}",
                annotation.span,
                annotation.label,
            );
            let source = self
                .sources
                .entry(annotation.label.to_string())
                .or_insert_with(|| Source {
                    text: annotation.source.to_string(),
                    annotations: Vec::new(),
                });
            source.annotations.push(OwnedAnnotation {
                span: annotation.span,
                message: annotation.message.to_string(),
                severity: annotation.severity,
            });
        }
        self
    }

    pub fn is_empty(&self) -> bool {
        self.sources.is_empty()
    }

    pub fn render(&self) -> String {
        let mut output = String::new();
        self.render_annotations(&mut output);
        output
    }

    fn render_annotations(&self, output: &mut String) {
        let mut first_annotation = true;

        for (label, source) in &self.sources {
            let lines = Lines::new(&source.text);

            let mut sorted: Vec<&OwnedAnnotation> = source.annotations.iter().collect();
            sorted.sort_by_key(|a| (a.span.start, a.span.end));

            for annotation in sorted {
                if !first_annotation {
                    output.push('\n');
                }
                first_annotation = false;

                if self.show_severity_label {
                    let label = match annotation.severity {
                        Severity::Error => "error",
                        Severity::Warning => "warning",
                    };
                    writeln!(output, "{label}: {}", annotation.message).unwrap();
                } else {
                    writeln!(output, "{}", annotation.message).unwrap();
                }

                if self.show_location {
                    let line = lines.line_of(annotation.span.start);
                    let column = source.text[lines.starts[line]..annotation.span.start]
                        .chars()
                        .count();
                    writeln!(
                        output,
                        "  --> {} (line {}, col {})",
                        label,
                        line + 1,
                        column + 1
                    )
                    .unwrap();
                }

                self.render_annotation(output, &source.text, &lines, &annotation.span);
            }
        }
    }

    fn render_annotation(
        &self,
        output: &mut String,
        text: &str,
        lines: &Lines,
        span: &Range<usize>,
    ) {
        let max_line_col_width = lines.content.len().to_string().len();
        let last = lines.content.len() - 1;

        let is_empty = span.is_empty();
        let anchor_line = cmp::min(lines.line_of(span.start), last);
        let (first_line, last_line) = if is_empty {
            (
                anchor_line.saturating_sub(self.lines_before),
                cmp::min(last, anchor_line + self.lines_after),
            )
        } else {
            (
                lines.line_of(span.start).saturating_sub(self.lines_before),
                cmp::min(last, lines.line_of(span.end) + self.lines_after),
            )
        };

        for (i, line) in lines.content.iter().enumerate() {
            if i < first_line || i > last_line {
                continue;
            }
            let line_text = &text[line.clone()];

            if self.show_line_numbers {
                write!(output, "{:width$} | ", i + 1, width = max_line_col_width).unwrap();
            }
            for c in line_text.chars() {
                match c {
                    '\t' => {
                        for _ in 0..self.tab_width {
                            output.push(' ');
                        }
                    }
                    c => output.push(c),
                }
            }
            output.push('\n');

            if is_empty {
                if i == anchor_line {
                    if self.show_line_numbers {
                        write!(output, "{:width$} | ", "", width = max_line_col_width).unwrap();
                    }
                    let indent: usize = text[line.clone()]
                        .char_indices()
                        .take_while(|(offset, _)| line.start + offset < span.start)
                        .map(|(_, ch)| self.char_display_width(ch))
                        .sum();
                    output.push_str(&" ".repeat(indent));
                    output.push(self.underline_char);
                    output.push('\n');
                }
            } else {
                let start = cmp::max(line.start, span.start);
                let end = cmp::min(line.end, span.end);
                if start < end {
                    let mut has_written_annotation = false;
                    if self.show_line_numbers {
                        write!(output, "{:width$} | ", "", width = max_line_col_width).unwrap();
                    }
                    for (offset, ch) in line_text.char_indices() {
                        let ch_start = line.start + offset;
                        let ch_end = ch_start + ch.len_utf8();
                        let width = self.char_display_width(ch);
                        if start <= ch_start && ch_end <= end {
                            has_written_annotation = true;
                            output.push_str(&self.underline_char.to_string().repeat(width));
                        } else if !has_written_annotation {
                            output.push_str(&" ".repeat(width));
                        }
                    }
                    output.push('\n');
                }
            }
        }
    }

    fn char_display_width(&self, ch: char) -> usize {
        if ch == '\t' {
            self.tab_width
        } else {
            ch.width().unwrap_or(0)
        }
    }
}

impl Default for Annotator {
    fn default() -> Self {
        Self::new()
    }
}

struct Lines {
    starts: Vec<usize>,
    content: Vec<Range<usize>>,
}

impl Lines {
    fn new(text: &str) -> Self {
        let mut starts = vec![0];
        starts.extend(text.match_indices('\n').map(|(i, _)| i + 1));

        let mut content: Vec<Range<usize>> = starts
            .iter()
            .enumerate()
            .map(|(i, &start)| {
                let end = starts.get(i + 1).map_or(text.len(), |next| next - 1);
                start..end
            })
            .collect();
        if text.ends_with('\n') {
            content.pop();
        }
        Self { starts, content }
    }

    fn line_of(&self, offset: usize) -> usize {
        match self.starts.binary_search(&offset) {
            Ok(idx) => idx,
            Err(idx) => idx.saturating_sub(1),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use expect_test::expect;

    fn chunks<'a>(
        label: &'a str,
        source: &'a str,
        is_separator: impl Fn(char) -> bool,
    ) -> Vec<Annotation<'a>> {
        let mut annotations = Vec::new();
        let mut run: Option<Range<usize>> = None;
        for (offset, ch) in source.char_indices() {
            let end = offset + ch.len_utf8();
            match (&mut run, is_separator(ch)) {
                (Some(range), false) => range.end = end,
                (None, false) => run = Some(offset..end),
                (Some(_), true) => annotations.push(run.take().unwrap()),
                (None, true) => {}
            }
        }
        annotations.extend(run);
        annotations
            .into_iter()
            .map(|span| Annotation {
                label,
                source,
                message: &source[span.clone()],
                span,
                severity: Severity::Error,
            })
            .collect()
    }

    #[test]
    fn with_severity_label() {
        let source = "line one\nline two\nline three\nline four";

        let annotations = chunks("input.txt", source, |ch| ch == '\n');

        let actual = Annotator::new()
            .with_severity_label()
            .annotate(annotations)
            .render();

        expect![[r#"
            error: line one
            1 | line one
              | ^^^^^^^^

            error: line two
            2 | line two
              | ^^^^^^^^

            error: line three
            3 | line three
              | ^^^^^^^^^^

            error: line four
            4 | line four
              | ^^^^^^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn end_of_input_range_is_a_single_caret() {
        let source = "foo(bar";
        let annotation = Annotation {
            label: "input.txt",
            source,
            span: source.len()..source.len(),
            message: "unexpected end of file",
            severity: Severity::Error,
        };

        let actual = Annotator::new().annotate([annotation]).render();

        expect![[r#"
            unexpected end of file
            1 | foo(bar
              |        ^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn end_of_input_range_after_trailing_newline_clamps_to_the_last_line() {
        let source = "foo bar {\n";
        let annotation = Annotation {
            label: "input.txt",
            source,
            span: source.len()..source.len(),
            message: "unexpected end of file",
            severity: Severity::Error,
        };

        let actual = Annotator::new().annotate([annotation]).render();

        expect![[r#"
            unexpected end of file
            1 | foo bar {
              |          ^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn with_location_info() {
        let source = "line one\nline two\nline three\nline four";

        let annotations = chunks("notes.txt", source, |ch| ch == '\n');

        let actual = Annotator::new()
            .with_location()
            .annotate(annotations)
            .render();

        expect![[r#"
            line one
              --> notes.txt (line 1, col 1)
            1 | line one
              | ^^^^^^^^

            line two
              --> notes.txt (line 2, col 1)
            2 | line two
              | ^^^^^^^^

            line three
              --> notes.txt (line 3, col 1)
            3 | line three
              | ^^^^^^^^^^

            line four
              --> notes.txt (line 4, col 1)
            4 | line four
              | ^^^^^^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn with_lines_before() {
        let source = "line one\nline two\nline three\nline four";

        let annotations = chunks("input.txt", source, |ch| ch == '\n');

        let actual = Annotator::new()
            .with_lines_before(2)
            .annotate(annotations)
            .render();

        expect![[r#"
            line one
            1 | line one
              | ^^^^^^^^

            line two
            1 | line one
            2 | line two
              | ^^^^^^^^

            line three
            1 | line one
            2 | line two
            3 | line three
              | ^^^^^^^^^^

            line four
            2 | line two
            3 | line three
            4 | line four
              | ^^^^^^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn with_lines_after() {
        let source = "line one\nline two\nline three\nline four";

        let annotations = chunks("input.txt", source, |ch| ch == '\n');

        let actual = Annotator::new()
            .with_lines_after(2)
            .annotate(annotations)
            .render();

        expect![[r#"
            line one
            1 | line one
              | ^^^^^^^^
            2 | line two
            3 | line three

            line two
            2 | line two
              | ^^^^^^^^
            3 | line three
            4 | line four

            line three
            3 | line three
              | ^^^^^^^^^^
            4 | line four

            line four
            4 | line four
              | ^^^^^^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn tab_expansion() {
        let source = "code\n\t\tcode\n\tcode";

        let annotations = chunks("input.txt", source, |ch| ch.is_whitespace());

        let actual = Annotator::new()
            .with_location()
            .annotate(annotations)
            .render();

        expect![[r#"
            code
              --> input.txt (line 1, col 1)
            1 | code
              | ^^^^

            code
              --> input.txt (line 2, col 3)
            2 |         code
              |         ^^^^

            code
              --> input.txt (line 3, col 2)
            3 |     code
              |     ^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn unicode_emoji_width() {
        let source = "😀 code";

        let annotations = chunks("input.txt", source, |ch| ch.is_whitespace());

        let actual = Annotator::new()
            .with_location()
            .annotate(annotations)
            .render();

        expect![[r#"
            😀
              --> input.txt (line 1, col 1)
            1 | 😀 code
              | ^^

            code
              --> input.txt (line 1, col 3)
            1 | 😀 code
              |    ^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn location_with_label() {
        let source = "some code";

        let annotations = chunks("input.txt", source, |ch| ch.is_whitespace());

        let actual = Annotator::new()
            .with_location()
            .annotate(annotations)
            .render();

        expect![[r#"
            some
              --> input.txt (line 1, col 1)
            1 | some code
              | ^^^^

            code
              --> input.txt (line 1, col 6)
            1 | some code
              |      ^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn lines_before_exceeds_start() {
        let source = "line one\nline two\nline three\nline four\nline five\nline six";

        let annotations = chunks("input.txt", source, |ch| ch == '\n');

        let actual = Annotator::new()
            .with_lines_before(1000)
            .annotate(annotations)
            .render();

        expect![[r#"
            line one
            1 | line one
              | ^^^^^^^^

            line two
            1 | line one
            2 | line two
              | ^^^^^^^^

            line three
            1 | line one
            2 | line two
            3 | line three
              | ^^^^^^^^^^

            line four
            1 | line one
            2 | line two
            3 | line three
            4 | line four
              | ^^^^^^^^^

            line five
            1 | line one
            2 | line two
            3 | line three
            4 | line four
            5 | line five
              | ^^^^^^^^^

            line six
            1 | line one
            2 | line two
            3 | line three
            4 | line four
            5 | line five
            6 | line six
              | ^^^^^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn multi_line_annotation() {
        let source = "line one\nline two\nline three\nline four\nline five";

        let annotations = chunks("input.txt", source, |ch| ch == 'n');

        let actual = Annotator::new().annotate(annotations).render();

        expect![[r#"
            li
            1 | line one
              | ^^

            e o
            1 | line one
              |    ^^^

            e
            li
            1 | line one
              |        ^
            2 | line two
              | ^^

            e two
            li
            2 | line two
              |    ^^^^^
            3 | line three
              | ^^

            e three
            li
            3 | line three
              |    ^^^^^^^
            4 | line four
              | ^^

            e four
            li
            4 | line four
              |    ^^^^^^
            5 | line five
              | ^^

            e five
            5 | line five
              |    ^^^^^^
        "#]]
        .assert_eq(&actual);
    }

    #[test]
    fn empty_source() {
        let annotation = Annotation {
            label: "input.txt",
            source: "",
            span: 0..0,
            message: "expected an item",
            severity: Severity::Error,
        };

        let actual = Annotator::new().annotate([annotation]).render();

        expect![[r#"
            expected an item
            1 | 
              | ^
        "#]]
        .assert_eq(&actual);
    }
}
