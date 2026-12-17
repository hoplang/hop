use thiserror::Error;

#[derive(Debug, Clone, PartialEq, Eq, Error)]
pub enum EvalError {
    #[error("Program exceeded the call depth limit of {limit}")]
    CallDepth { limit: usize },
    #[error("An array exceeded the array length limit of {limit}")]
    ArrayLength { limit: usize },
    #[error("A string exceeded the string length limit of {limit} bytes")]
    StringLength { limit: usize },
    #[error("An Html value exceeded the Html size limit of {limit}")]
    HtmlSize { limit: usize },
    #[error("An evaluation exceeded the op count limit of {limit}")]
    OpCount { limit: usize },
}
