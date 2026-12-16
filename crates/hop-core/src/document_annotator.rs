use annotator::{Annotation, Annotator, Severity};

use crate::diagnostic::Diagnostic;
use crate::diagnostic_severity::DiagnosticSeverity;

/// A printer that displays the source code of a [Document](crate::Document)
/// annotated with [Diagnostics](crate::Diagnostic).
#[derive(Default)]
pub struct DocumentAnnotator {
    inner: Annotator,
}

impl DocumentAnnotator {
    pub fn new() -> Self {
        Self::default()
    }

    /// Prefix every message with its severity, as in `error: ...`.
    pub fn with_severity_label(mut self) -> Self {
        self.inner = self.inner.with_severity_label();
        self
    }

    pub fn with_lines_before(mut self, n: usize) -> Self {
        self.inner = self.inner.with_lines_before(n);
        self
    }

    pub fn with_location(mut self) -> Self {
        self.inner = self.inner.with_location();
        self
    }

    #[cfg(test)]
    pub fn without_location(mut self) -> Self {
        self.inner = self.inner.without_location();
        self
    }

    #[cfg(test)]
    pub fn without_line_numbers(mut self) -> Self {
        self.inner = self.inner.without_line_numbers();
        self
    }

    pub fn annotate(&mut self, diagnostics: impl IntoIterator<Item = Diagnostic>) -> &mut Self {
        for diagnostic in diagnostics {
            let range = diagnostic.range();
            self.inner.annotate([Annotation {
                label: range.document_id().as_str(),
                source: range.full_source(),
                span: range.start()..range.end(),
                message: diagnostic.message(),
                severity: match diagnostic.severity() {
                    DiagnosticSeverity::Error => Severity::Error,
                    DiagnosticSeverity::Warning => Severity::Warning,
                },
            }]);
        }
        self
    }

    pub fn is_empty(&self) -> bool {
        self.inner.is_empty()
    }

    pub fn render(&self) -> String {
        self.inner.render()
    }
}
