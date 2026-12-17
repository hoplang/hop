use super::Session;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::ir::flat_to_js::{island_module, island_program, release_module, release_runtime};
use crate::ir::{
    DocumentShell, IslandInjection, erase_islands, flat_to_writer, insert_html_markers,
    optimize_flat, transpile,
};
use crate::target_language::TargetLanguage;
use std::collections::HashMap;
use std::sync::Arc;

pub struct BuildOptions<'a> {
    pub target_language: TargetLanguage,
    pub css_link_href: &'a str,
    pub js_script_src: Option<&'a str>,
    pub asset_prefix: Option<&'a str>,
    pub experimental_islands_feature_enabled: bool,
    pub asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
}

pub struct BuildOutput {
    pub server_code: String,
    pub assets: Vec<(String, String)>,
}

impl Session {
    pub fn build(&self, options: BuildOptions<'_>) -> BuildOutput {
        let (flat, pages) = self.compile_flat(None, options.asset_path_rewriter.clone());
        if !options.experimental_islands_feature_enabled {
            let shells: HashMap<_, _> = pages
                .iter()
                .map(|page| {
                    let shell = DocumentShell::new(
                        Some(options.css_link_href),
                        options.js_script_src,
                        None,
                    );
                    (page.name.clone(), shell)
                })
                .collect();
            let writer = flat_to_writer(optimize_flat(erase_islands(flat)), &pages, &shells);
            return BuildOutput {
                server_code: transpile(options.target_language, &writer),
                assets: Vec::new(),
            };
        }
        let flat = insert_html_markers(flat);
        let url = |path: &str| match options.asset_prefix {
            Some(prefix) => format!("/{prefix}/{path}"),
            None => format!("/{path}"),
        };
        let runtime = release_runtime();
        let runtime_path = format!("hop/runtime-{:08x}.js", crc32fast::hash(runtime.as_bytes()));
        let runtime_src = url(&runtime_path);
        let mut assets = Vec::new();
        let mut shells = HashMap::new();
        for page in &pages {
            let module = island_program(flat.clone(), page).map(|(client, islands)| {
                let source = island_module(client, &islands);
                release_module(&format!("{source}$.start(islands);\n"))
            });
            let module_src = module.map(|module| {
                let path = format!(
                    "hop/{}-{:08x}.js",
                    page.name,
                    crc32fast::hash(module.as_bytes())
                );
                let src = url(&path);
                assets.push((path, module));
                src
            });
            let shell = DocumentShell::new(
                Some(options.css_link_href),
                options.js_script_src,
                module_src
                    .as_deref()
                    .map(|module_src| IslandInjection::Release {
                        runtime_src: &runtime_src,
                        module_src,
                    }),
            );
            shells.insert(page.name.clone(), shell);
        }
        if !assets.is_empty() {
            assets.push((runtime_path, runtime));
        }
        let writer = flat_to_writer(optimize_flat(flat), &pages, &shells);
        BuildOutput {
            server_code: transpile(options.target_language, &writer),
            assets,
        }
    }
}
