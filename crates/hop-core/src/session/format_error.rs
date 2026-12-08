use crate::document_id::DocumentId;

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum FormatError {
    #[error("Document '{}' not found", .0.as_str())]
    DocumentNotFound(DocumentId),

    #[error("Cannot format document '{}': it has parse errors", .0.as_str())]
    HasParseErrors(DocumentId),
}
