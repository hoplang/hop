use crate::root_relative_file_path::RootRelativeFilePath;
use crate::root_relative_path::RootRelativePath;
use crate::root_relative_path_error::RootRelativePathError;

/// A [RootRelativeFilePath] that stays inside the root.
#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct RootContainedFilePath(RootRelativeFilePath);

impl RootContainedFilePath {
    /// Parse a relative path that names a file inside the root.
    ///
    /// `.` and `..` components are folded, so `src/../main.css` becomes
    /// `main.css`, while `../secrets.css` is rejected.
    pub fn new(path: &str) -> Result<Self, RootRelativePathError> {
        let path = RootRelativeFilePath::new(path)?;
        // Normalization leaves `..` components only at the start.
        if path.as_str().starts_with("../") {
            return Err(RootRelativePathError::EscapesRoot);
        }
        Ok(RootContainedFilePath(path))
    }

    /// See [RootRelativeFilePath::file_name].
    pub fn file_name(&self) -> &str {
        self.0.file_name()
    }

    /// See [RootRelativeFilePath::extension].
    pub fn extension(&self) -> Option<&str> {
        self.0.extension()
    }

    pub fn as_str(&self) -> &str {
        self.0.as_str()
    }
}

impl AsRef<RootRelativePath> for RootContainedFilePath {
    fn as_ref(&self) -> &RootRelativePath {
        self.0.as_ref()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn accept(input: &str) {
        assert!(RootContainedFilePath::new(input).is_ok());
    }

    fn accept_as(input: &str, expected: &str) {
        assert_eq!(
            RootContainedFilePath::new(input).unwrap().as_str(),
            expected
        );
    }

    fn reject(input: &str, expected: RootRelativePathError) {
        assert_eq!(RootContainedFilePath::new(input), Err(expected));
    }

    #[test]
    fn accepts_simple_path() {
        accept("utils.txt");
    }

    #[test]
    fn accepts_nested_path() {
        accept("components/button.txt");
        accept("docs/ui.txt");
    }

    #[test]
    fn accepts_path_with_hyphen() {
        accept("my-component.txt");
    }

    #[test]
    fn accepts_path_with_underscore() {
        accept("my_component.txt");
    }

    #[test]
    fn accepts_deeply_nested_path() {
        accept("a/b/c/d.txt");
    }

    #[test]
    fn rejects_empty_path() {
        reject("", RootRelativePathError::Empty);
    }

    #[test]
    fn rejects_path_starting_with_separator() {
        reject("/utils.txt", RootRelativePathError::MustBeRelative);
    }

    #[test]
    fn rejects_path_with_empty_component() {
        reject(
            "utils//components.txt",
            RootRelativePathError::EmptyComponent,
        );
    }

    #[test]
    fn accepts_path_with_space() {
        accept("my component.txt");
    }

    #[test]
    fn rejects_path_with_colon() {
        reject(
            "my::component.txt",
            RootRelativePathError::InvalidCharacter(':'),
        );
    }

    #[test]
    fn folds_parent_component() {
        accept_as("src/../main.txt", "main.txt");
    }

    #[test]
    fn folds_current_component() {
        accept_as("./main.txt", "main.txt");
        accept_as("src/./main.txt", "src/main.txt");
    }

    #[test]
    fn rejects_path_outside_the_root() {
        reject("../secrets.css", RootRelativePathError::EscapesRoot);
    }

    #[test]
    fn rejects_path_that_names_no_file() {
        reject("src/..", RootRelativePathError::NoFileName);
    }

    #[test]
    fn accepts_dotfiles_and_multiple_dots() {
        accept(".hidden.txt");
        accept("...txt");
        accept("a.b.c.txt");
    }
}
