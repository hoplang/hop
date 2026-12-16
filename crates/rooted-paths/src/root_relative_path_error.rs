use thiserror::Error;

/// Error type for invalid [RootRelativePaths](crate::RootRelativePath).
#[derive(Debug, Clone, PartialEq, Eq, Error)]
pub enum RootRelativePathError {
    #[error("path cannot be empty")]
    Empty,

    #[error("path must not start with '/'")]
    MustBeRelative,

    #[error("path must start with '/'")]
    MustBeRootAnchored,

    #[error("path cannot end with '/'")]
    EndsWithSeparator,

    #[error("path contains an empty component")]
    EmptyComponent,

    #[error("path contains invalid character: '{0}'")]
    InvalidCharacter(char),

    #[error("path does not name a file")]
    NoFileName,

    #[error("path must not point outside the root")]
    EscapesRoot,
}
