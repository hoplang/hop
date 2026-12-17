use super::Session;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::diagnostic_severity::DiagnosticSeverity;
use crate::document::CheapString;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_to_js::{PROBES_MODULE, RUNTIME_MODULES, emit, js_string, should_inline};
use crate::ir::inline_function_calls;
use crate::ir::ir_page::IrPage;
use crate::ir::runtime::random::{LeafValues, random_value};
use crate::ir::runtime::value::Value;
use crate::ir::wire_format::encode_page_args;
use crate::split_mix64::SplitMix64;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::type_name::TypeName;
use std::sync::Arc;

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum PageJsError {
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
}

impl Session {
    pub fn runtime_module(file: &str) -> Option<&'static str> {
        RUNTIME_MODULES
            .into_iter()
            .chain([PROBES_MODULE])
            .find(|(name, _)| *name == file)
            .map(|(_, source)| source)
    }

    pub fn compile_page_module(
        &self,
        page: &str,
        seed: u32,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Result<String, PageJsError> {
        let page_name = self.page_to_compile(page)?;
        let (program, pages) = self.compile_flat(Some(&page_name), asset_path_rewriter);
        let program = inline_function_calls(program, should_inline);
        let ir_page = pages
            .iter()
            .find(|ir_page| ir_page.name == page_name)
            .expect("the program compiles the page");
        let mut entrypoints = vec![("body", ir_page.body)];
        entrypoints.extend(ir_page.head.map(|head| ("head", head)));
        let head = if ir_page.head.is_some() {
            "head"
        } else {
            "() => []"
        };
        let args = encode_page_args(&self.random_page_args(&page_name, &program, &pages, seed));
        Ok(format!(
            "{}const args = $.parsePageArgs({});\nexport const page = {{ head: $.program(args, {head}), body: $.program(args, body) }};\n",
            emit(&program, &entrypoints),
            js_string(&args)
        ))
    }

    pub fn random_page_args_json(&self, page: &str, seed: u32) -> Result<String, PageJsError> {
        let page_name = self.page_to_compile(page)?;
        let (program, pages) = self.compile_flat(Some(&page_name), None);
        let args = self.random_page_args(&page_name, &program, &pages, seed);
        Ok(encode_page_args(&args))
    }

    fn page_to_compile(&self, page: &str) -> Result<TypeName, PageJsError> {
        if self.parse_errors.values().any(|errors| !errors.is_empty()) {
            return Err(PageJsError::ParseErrors);
        }
        if self
            .type_errors
            .values()
            .flatten()
            .any(|error| error.severity() == DiagnosticSeverity::Error)
        {
            return Err(PageJsError::TypeErrors);
        }
        let page_name = TypeName::new(CheapString::new(page.to_string())).map_err(|error| {
            PageJsError::InvalidPageName {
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
            return Err(PageJsError::PageNotFound {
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

#[cfg(test)]
mod tests {
    use super::super::test_support::session_from_archive;
    use super::*;
    use expect_test::expect;
    use indoc::indoc;
    use txtar::Archive;

    fn session() -> Session {
        let session = session_from_archive(&Archive::from(indoc! {r#"
            -- main.hop --
            record Item {label: String, count: Int}

            enum Kind { A, B{count: Int} }

            page Main(item: Item, items: Array[Item], kind: Kind, maybe: Option[String], flag: Bool, ratio: Float) {
              fn head() -> Html {
                <title text={item.label}/>
              }
              fn body() -> Html {
                <>
                  <p>{item.label}:{item.count.to_string()}</p>
                  {for other in items {
                    <i>{other.label}</i>
                  }}
                  {match kind {
                    Kind::A => <b>A</b>,
                    Kind::B{count} => <b>B{count.to_string()}</b>,
                  }}
                  {match maybe {
                    Some(text) => <s>{text}</s>,
                    None => <s>none</s>,
                  }}
                  {match flag {
                    true => <u>yes</u>,
                    false => <u>no</u>,
                  }}
                  <em>{ratio.to_int().to_string()}</em>
                </>
              }
            }
        "#}));
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        session
    }

    #[test]
    fn the_args_of_a_page_are_a_json_object_of_its_parameters() {
        let args = session().random_page_args_json("Main", 0).unwrap();
        expect![[r#"{"item":{"label":"bar","count":26},"items":[{"label":"bar","count":14}],"kind":{"_tag":"A"},"maybe":{"_tag":"Some","value":"baz"},"flag":true,"ratio":{"$f":"4057ccff15b153bd"}}"#]].assert_eq(&args);
    }

    #[test]
    fn a_page_the_session_does_not_declare_is_not_found() {
        let error = session().compile_page_module("Other", 0, None).unwrap_err();
        expect!["Page 'Other' not found. Available pages: Main"].assert_eq(&error.to_string());
    }
}
