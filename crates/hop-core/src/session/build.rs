use super::Session;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::ir::{DocumentShell, flat_to_writer, optimize_flat, transpile};
use crate::target_language::TargetLanguage;
use std::collections::HashMap;
use std::sync::Arc;

pub struct BuildOptions<'a> {
    pub target_language: TargetLanguage,
    pub css_link_href: &'a str,
    pub js_script_src: Option<&'a str>,
    pub asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
}

pub struct BuildOutput {
    pub server_code: String,
}

impl Session {
    pub fn build(&self, options: BuildOptions<'_>) -> BuildOutput {
        let (flat, pages) = self.compile_flat(None, options.asset_path_rewriter.clone());
        let shells: HashMap<_, _> = pages
            .iter()
            .map(|page| {
                let shell = DocumentShell::new(Some(options.css_link_href), options.js_script_src);
                (page.name.clone(), shell)
            })
            .collect();
        let writer = flat_to_writer(optimize_flat(flat), &pages, &shells);
        BuildOutput {
            server_code: transpile(options.target_language, &writer),
        }
    }
}
