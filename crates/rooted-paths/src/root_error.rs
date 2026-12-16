use crate::root_relative_path_error::RootRelativePathError;
use std::path::PathBuf;
use thiserror::Error;

#[derive(Debug, Error)]
pub enum RootError {
    #[error("Path {path:?} is not inside the root at {root:?}")]
    OutsideRoot { path: PathBuf, root: PathBuf },

    #[error("Path {path:?} is not valid UTF-8")]
    NotUtf8 { path: PathBuf },

    #[error("Path {path:?} cannot name a file inside the root")]
    InvalidPath {
        path: PathBuf,
        #[source]
        source: RootRelativePathError,
    },
}
