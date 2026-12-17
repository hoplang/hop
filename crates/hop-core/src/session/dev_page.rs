use super::Session;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::diagnostic_severity::DiagnosticSeverity;
use crate::document::CheapString;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_to_js::{PROBES_MODULE, RUNTIME_MODULES, island_module, island_program};
use crate::ir::ir_page::IrPage;
use crate::ir::runtime::flat_evaluator::{Limits, evaluate_page};
use crate::ir::runtime::random::{LeafValues, random_value};
use crate::ir::runtime::value::Value;
use crate::ir::{DocumentShell, IslandInjection, insert_html_markers};
use crate::split_mix64::SplitMix64;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::type_name::TypeName;
use std::sync::Arc;

const DEV_LIMITS: Limits = Limits {
    call_depth: 256,
    op_count: 10_000_000,
};

const DEV_STACK_BYTES: usize = 256 << 20;

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum DevPageError {
    #[error("Cannot compile page: program has parse errors")]
    ParseErrors,

    #[error("Cannot compile page: program has type errors")]
    TypeErrors,

    #[error("Invalid page name '{page}': {reason}")]
    InvalidPageName { page: String, reason: String },

    #[error("Page '{page}' not found. Available pages: {}", available.join(", "))]
    PageNotFound {
        page: String,
        available: Vec<String>,
    },

    #[error("Cannot render page: {message}")]
    Evaluation { message: String },
}

pub struct DevPage {
    pub html: String,
    pub module: Option<(String, String)>,
}

impl Session {
    pub fn runtime_module(file: &str) -> Option<&'static str> {
        RUNTIME_MODULES
            .into_iter()
            .chain([PROBES_MODULE])
            .find(|(name, _)| *name == file)
            .map(|(_, source)| source)
    }

    pub fn render_dev_page(
        &self,
        page: &str,
        seed: u32,
        css_href: &str,
        shell_src: &str,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Result<DevPage, DevPageError> {
        let page_name = self.page_to_compile(page)?;
        let (program, pages) = self.compile_flat(Some(&page_name), asset_path_rewriter);
        let program = insert_html_markers(program);
        let ir_page = pages
            .iter()
            .find(|ir_page| ir_page.name == page_name)
            .expect("the program compiles the page");
        let module = island_program(program.clone(), ir_page).map(|(client, islands)| {
            let source = island_module(client, &islands);
            let path = format!(
                "hop/{page_name}-{:08x}.js",
                crc32fast::hash(source.as_bytes())
            );
            (path, source)
        });
        let module_src = module.as_ref().map(|(path, _)| format!("/{path}"));
        let shell = DocumentShell::new(
            Some(css_href),
            Some(shell_src),
            module_src
                .as_deref()
                .map(|module_src| IslandInjection::Dev { module_src }),
        );
        // TODO: Rewrite Flat evaluator so we don't need to grow the stack.
        let html = std::thread::scope(|scope| {
            std::thread::Builder::new()
                .stack_size(DEV_STACK_BYTES)
                .spawn_scoped(scope, || {
                    let args = self.random_page_args(&page_name, &program, &pages, seed);
                    evaluate_page(
                        &program,
                        &pages,
                        &page_name,
                        args.into_iter().collect(),
                        Some(&shell),
                        DEV_LIMITS,
                    )
                })
                .expect("the render thread starts")
                .join()
                .expect("a render does not panic")
        })
        .map_err(|error| DevPageError::Evaluation {
            message: error.to_string(),
        })?;
        let mut hasher = crc32fast::Hasher::new();
        hasher.update(html.as_bytes());
        if let Some((_, source)) = &module {
            hasher.update(source.as_bytes());
        }
        let mut html = html;
        html.insert_str(
            shell.before_head.len(),
            &format!(
                "<meta name=\"hop-version\" content=\"{:08x}\">\n",
                hasher.finalize()
            ),
        );
        Ok(DevPage { html, module })
    }

    fn page_to_compile(&self, page: &str) -> Result<TypeName, DevPageError> {
        if self.parse_errors.values().any(|errors| !errors.is_empty()) {
            return Err(DevPageError::ParseErrors);
        }
        if self
            .type_errors
            .values()
            .flatten()
            .any(|error| error.severity() == DiagnosticSeverity::Error)
        {
            return Err(DevPageError::TypeErrors);
        }
        let page_name = TypeName::new(CheapString::new(page.to_string())).map_err(|error| {
            DevPageError::InvalidPageName {
                page: page.to_string(),
                reason: error.to_string(),
            }
        })?;
        let declared = self.typed_modules.values().any(|module| {
            module
                .page_declarations()
                .iter()
                .any(|decl| decl.name == page_name)
        });
        if !declared {
            return Err(DevPageError::PageNotFound {
                page: page.to_string(),
                available: self.page_names(),
            });
        }
        Ok(page_name)
    }

    fn random_page_args(
        &self,
        page_name: &TypeName,
        program: &FlatProgram,
        pages: &[IrPage],
        seed: u32,
    ) -> Vec<(AttributeName, Value<'static>)> {
        let mut rng = SplitMix64::new(u64::from(seed));
        let page_decl = self
            .typed_modules
            .values()
            .find_map(|module| {
                module
                    .page_declarations()
                    .iter()
                    .find(|page| page.name == *page_name)
            })
            .expect("the session declares the page");
        let page = pages
            .iter()
            .find(|page| page.name == *page_name)
            .expect("the program compiles the page");
        let parameters = &program.entrypoints[page.body.index()].parameters;
        page_decl
            .params
            .iter()
            .map(|param| {
                let name: AttributeName = param.var_name.clone().into();
                let parameter = parameters
                    .iter()
                    .find(|parameter| parameter.name == name)
                    .expect("the body declares every parameter of the page");
                let value = random_value(
                    &mut rng,
                    &parameter.binder.typ,
                    &program.types,
                    LeafValues::Placeholders,
                );
                (name, value)
            })
            .collect()
    }
}
