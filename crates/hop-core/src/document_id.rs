use crate::root_contained_file_path::RootContainedFilePath;

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum DocumentId {
    Project(RootContainedFilePath),
    Prelude,
}

impl DocumentId {
    pub fn as_str(&self) -> &str {
        match self {
            DocumentId::Project(path) => path.as_str(),
            DocumentId::Prelude => "<prelude>",
        }
    }
}
