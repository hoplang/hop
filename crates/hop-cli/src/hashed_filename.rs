use crate::project::Project;
use anyhow::Result;
use rooted_paths::RootRelativeFilePath;
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::Path;

/// Replace every run of characters outside `[A-Za-z0-9._-]` with a single
/// `-`, so the result is safe to use unencoded in a URL and as a filename on
/// any filesystem.
fn sanitize_filename_part(part: &str) -> String {
    let mut out = String::with_capacity(part.len());
    let mut pending_dash = false;
    for c in part.chars() {
        if c.is_ascii_alphanumeric() || matches!(c, '.' | '_' | '-') {
            if pending_dash && !out.is_empty() {
                out.push('-');
            }
            pending_dash = false;
            out.push(c);
        } else {
            pending_dash = true;
        }
    }
    out
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct HashedFilename(String);

impl HashedFilename {
    pub fn new(filename: &str, content: &[u8]) -> HashedFilename {
        let hash = format!("{:08x}", crc32fast::hash(content));
        let p = Path::new(filename);
        let stem = p.file_stem().and_then(|s| s.to_str()).unwrap_or("");
        let stem = match sanitize_filename_part(stem) {
            s if s.is_empty() => "asset".to_string(),
            s => s,
        };
        let ext = p
            .extension()
            .and_then(|e| e.to_str())
            .map(sanitize_filename_part)
            .filter(|e| !e.is_empty());
        HashedFilename(match ext {
            Some(ext) => format!("{stem}-{hash}.{ext}"),
            None => format!("{stem}-{hash}"),
        })
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl std::borrow::Borrow<str> for HashedFilename {
    fn borrow(&self) -> &str {
        &self.0
    }
}

pub fn compute_hashed_filenames(
    asset_paths: &BTreeSet<RootRelativeFilePath>,
    project: &Project,
) -> Result<BTreeMap<RootRelativeFilePath, HashedFilename>> {
    let mut hashed_filenames = BTreeMap::new();
    for asset_path in asset_paths {
        let full_path = project.root().resolve(asset_path);

        let bytes = fs::read(&full_path).map_err(|e| {
            anyhow::anyhow!("Failed to read asset {:?} for hashing: {}", full_path, e)
        })?;

        hashed_filenames.insert(
            asset_path.clone(),
            HashedFilename::new(asset_path.file_name(), &bytes),
        );
    }

    Ok(hashed_filenames)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn output_filenames_are_sanitized() {
        let name = |filename| HashedFilename::new(filename, b"").0;
        assert_eq!(name("logo.svg"), "logo-00000000.svg");
        assert_eq!(name("My Logo.svg"), "My-Logo-00000000.svg");
        assert_eq!(
            name("Inter Variable (v3).woff2"),
            "Inter-Variable-v3-00000000.woff2"
        );
        assert_eq!(name("ünicode#1.svg"), "nicode-1-00000000.svg");
        assert_eq!(name("README"), "README-00000000");
        assert_eq!(name(" "), "asset-00000000");
        assert_eq!(name(".hidden.svg"), ".hidden-00000000.svg");
    }
}
