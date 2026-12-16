use std::path::{Component, Path, PathBuf};

use crate::root_contained_file_path::RootContainedFilePath;
use crate::root_error::RootError;
use crate::root_relative_path::RootRelativePath;

/// An absolute directory that relative paths are resolved against.
#[derive(Debug, Clone)]
pub struct Root {
    path: PathBuf,
}

impl Root {
    /// Construct a root from an absolute directory path.
    ///
    /// # Panics
    ///
    /// If `path` is relative.
    pub fn new(path: &Path) -> Root {
        assert!(
            path.is_absolute(),
            "root must be an absolute path, got {path:?}"
        );
        Root {
            path: normalize(path),
        }
    }

    /// The absolute directory path this root was constructed from.
    pub fn as_path(&self) -> &Path {
        &self.path
    }

    /// Convert an absolute file path to a [`RootContainedFilePath`].
    pub fn relativize(&self, path: &Path) -> Result<RootContainedFilePath, RootError> {
        let normalized = normalize(path);
        let relative_path =
            normalized
                .strip_prefix(&self.path)
                .map_err(|_| RootError::OutsideRoot {
                    path: path.to_path_buf(),
                    root: self.path.clone(),
                })?;

        let components = relative_path
            .components()
            .map(|component| component.as_os_str().to_str())
            .collect::<Option<Vec<_>>>()
            .ok_or_else(|| RootError::NotUtf8 {
                path: path.to_path_buf(),
            })?;

        RootContainedFilePath::new(&components.join("/")).map_err(|source| RootError::InvalidPath {
            path: path.to_path_buf(),
            source,
        })
    }

    /// Convert a [`RootRelativePath`], or a path type that wraps one, to an
    /// absolute file path.
    ///
    /// Leading `..` components in the path are folded into the root, so the
    /// result may lie outside the root.
    pub fn resolve(&self, path: impl AsRef<RootRelativePath>) -> PathBuf {
        normalize(&self.path.join(path.as_ref().as_str()))
    }
}

/// Fold `.` and `..` components without touching the filesystem.
///
/// A `..` directly under the filesystem root is dropped, as the OS would do.
fn normalize(path: &Path) -> PathBuf {
    let mut normalized = PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                if !matches!(
                    normalized.components().next_back(),
                    None | Some(Component::RootDir) | Some(Component::Prefix(_))
                ) {
                    normalized.pop();
                }
            }
            other => normalized.push(other),
        }
    }
    normalized
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::root_relative_path_error::RootRelativePathError;

    fn root() -> Root {
        Root::new(Path::new("/work/app"))
    }

    #[test]
    #[should_panic(expected = "root must be an absolute path")]
    fn new_rejects_a_relative_path() {
        Root::new(Path::new("work/app"));
    }

    #[test]
    fn new_folds_relative_components() {
        assert_eq!(
            Root::new(Path::new("/work/./tmp/../app")).as_path(),
            Path::new("/work/app")
        );
    }

    #[test]
    fn relativize_folds_relative_components() {
        let path = root()
            .relativize(Path::new("/work/app/src/../main.txt"))
            .unwrap();
        assert_eq!(path.as_str(), "main.txt");
    }

    #[test]
    fn relativize_does_not_escape_the_root() {
        let result = root().relativize(Path::new("/work/app/../other/main.txt"));
        assert!(
            matches!(result, Err(RootError::OutsideRoot { .. })),
            "Expected OutsideRoot error, got: {:?}",
            result
        );
    }

    #[test]
    fn relativize() {
        let path = root()
            .relativize(Path::new("/work/app/src/components/button.txt"))
            .unwrap();
        assert_eq!(path.as_str(), "src/components/button.txt");

        let path = root().relativize(Path::new("/work/app/main.txt")).unwrap();
        assert_eq!(path.as_str(), "main.txt");
    }

    #[test]
    fn relativize_outside_the_root() {
        let result = root().relativize(Path::new("/some/other/path/file.txt"));
        assert!(
            matches!(result, Err(RootError::OutsideRoot { .. })),
            "Expected OutsideRoot error, got: {:?}",
            result
        );
    }

    #[test]
    fn relativize_invalid_name() {
        let result = root().relativize(Path::new("/work/app"));
        assert!(
            matches!(
                result,
                Err(RootError::InvalidPath {
                    source: RootRelativePathError::Empty,
                    ..
                })
            ),
            "Expected InvalidPath error, got: {:?}",
            result
        );
    }

    #[test]
    #[cfg(unix)]
    fn relativize_rejects_non_utf8() {
        use std::ffi::OsStr;
        use std::os::unix::ffi::OsStrExt;

        let path = Path::new(OsStr::from_bytes(b"/work/app/caf\xE9.txt"));
        let result = root().relativize(path);
        assert!(
            matches!(result, Err(RootError::NotUtf8 { .. })),
            "Expected NotUtf8 error, got: {:?}",
            result
        );
    }

    #[test]
    fn resolve() {
        let inside = RootRelativePath::from_root_anchored("/icons/star.svg").unwrap();
        assert_eq!(
            root().resolve(&inside),
            PathBuf::from("/work/app/icons/star.svg")
        );

        let outside = RootRelativePath::from_root_anchored("/../shared/logo.svg").unwrap();
        assert_eq!(
            root().resolve(&outside),
            PathBuf::from("/work/shared/logo.svg")
        );

        let output_dir = RootRelativePath::new("dist/public").unwrap();
        assert_eq!(
            root().resolve(&output_dir),
            PathBuf::from("/work/app/dist/public")
        );

        let sibling = RootRelativePath::new("../images").unwrap();
        assert_eq!(root().resolve(&sibling), PathBuf::from("/work/images"));
    }
}
