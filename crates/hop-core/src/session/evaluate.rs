use super::Session;
use super::evaluate_page_error::EvaluatePageError;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::diagnostic_severity::DiagnosticSeverity;
use crate::document::CheapString;
use crate::ir;
use crate::ir::flat_program::FlatProgram;
use crate::ir::ir_page::IrPage;
use crate::ir::runtime::EvalError;
use crate::ir::runtime::random::{LeafValues, random_value};
use crate::ir::runtime::value::Value;
use crate::ir::{DocumentShell, Stylesheet, optimize_flat};
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::type_name::TypeName;
use rand::SeedableRng;
use rand::rngs::Xoshiro256PlusPlus;
use std::collections::HashMap;
use std::sync::Arc;

impl Session {
    /// Evaluate a page given a document and page name.
    #[cfg(test)]
    fn evaluate_page_with_values(
        &self,
        page_name: &TypeName,
        args: HashMap<AttributeName, ir::runtime::value::Value<'static>>,
        generated_tailwind_css: Option<&str>,
        skip_optimization: bool,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Result<String, EvaluatePageError> {
        self.evaluate_page_with(
            page_name,
            |_, _| args,
            generated_tailwind_css,
            skip_optimization,
            asset_path_rewriter,
        )
    }

    fn evaluate_page_with(
        &self,
        page_name: &TypeName,
        args: impl FnOnce(
            &FlatProgram,
            &[IrPage],
        ) -> HashMap<AttributeName, ir::runtime::value::Value<'static>>,
        generated_tailwind_css: Option<&str>,
        skip_optimization: bool,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Result<String, EvaluatePageError> {
        // Refuse to evaluate if there are errors in any document
        if self.parse_errors.values().any(|errors| !errors.is_empty()) {
            return Err(EvaluatePageError::ParseErrors);
        }
        if self
            .type_errors
            .values()
            .flatten()
            .any(|error| error.severity() == DiagnosticSeverity::Error)
        {
            return Err(EvaluatePageError::TypeErrors);
        }

        let (flat_program, pages) = self.compile_flat(Some(page_name), asset_path_rewriter);
        let flat_program = if skip_optimization {
            flat_program
        } else {
            optimize_flat(flat_program)
        };
        let args = args(&flat_program, &pages);
        let shell = DocumentShell::new(generated_tailwind_css.map(Stylesheet::Inline), None);
        let rendered = ir::runtime::flat_evaluator::evaluate_page(
            &flat_program,
            &pages,
            page_name,
            args,
            Some(&shell),
        );

        rendered.map_err(|e| match e {
            EvalError::PageNotFound { page } => EvaluatePageError::PageNotFound {
                page: page.to_string(),
                available: self.page_names(),
            },
            EvalError::MissingParameter { param, .. } => EvaluatePageError::MissingParameter {
                page: page_name.to_string(),
                param: param.to_string(),
            },
            EvalError::CallDepthLimit { limit } => EvaluatePageError::CallDepthLimit { limit },
            EvalError::ArrayLengthLimit { limit } => EvaluatePageError::ArrayLengthLimit { limit },
            EvalError::StringLengthLimit { limit } => {
                EvaluatePageError::StringLengthLimit { limit }
            }
            EvalError::HtmlSizeLimit { limit } => EvaluatePageError::HtmlSizeLimit { limit },
            EvalError::OpCountLimit { limit } => EvaluatePageError::OpCountLimit { limit },
        })
    }

    /// Evaluate a page with randomly generated parameter values derived from `seed`.
    pub fn evaluate_page_with_random_values(
        &self,
        page: &str,
        seed: u32,
        generated_tailwind_css: Option<&str>,
        skip_optimization: bool,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Result<String, EvaluatePageError> {
        let page_name = TypeName::new(CheapString::new(page.to_string())).map_err(|e| {
            EvaluatePageError::InvalidPageName {
                page: page.to_string(),
                reason: e.to_string(),
            }
        })?;

        let declared = self.typed_modules.values().any(|module| {
            module
                .page_declarations()
                .iter()
                .any(|page| page.name == page_name)
        });
        if !declared {
            return Err(EvaluatePageError::PageNotFound {
                page: page.to_string(),
                available: self.page_names(),
            });
        }

        let args = |program: &FlatProgram, pages: &[IrPage]| {
            let args = self.random_page_args(&page_name, program, pages, seed);
            args.into_iter().collect()
        };

        self.evaluate_page_with(
            &page_name,
            args,
            generated_tailwind_css,
            skip_optimization,
            asset_path_rewriter,
        )
    }

    pub(super) fn random_page_args(
        &self,
        page_name: &TypeName,
        program: &FlatProgram,
        pages: &[IrPage],
        seed: u32,
    ) -> Vec<(AttributeName, Value<'static>)> {
        let mut rng = Xoshiro256PlusPlus::seed_from_u64(u64::from(seed));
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

    #[test]
    fn should_render_the_document_around_the_head_and_the_body() {
        let session = session_from_archive(&Archive::from(indoc! {r#"
            -- main.hop --
            page Main() {
              fn head() -> Html {
                <title>Hi</title>
              }
              fn body() -> Html {
                <p>Hello</p>
              }
            }
        "#}));

        let main = TypeName::parse("Main").unwrap();
        let result = session
            .evaluate_page_with_values(
                &main,
                HashMap::new(),
                Some(".text-red { color: red; }"),
                false,
                None,
            )
            .expect("Should evaluate successfully");

        expect![[r#"
            <!doctype html>
            <html>
            <head>
            <meta charset="utf-8">
            <meta content="width=device-width, initial-scale=1" name="viewport">
            <title>Hi</title><style>.text-red { color: red; }</style>
            </head>
            <body>
            <p>Hello</p></body>
            </html>
        "#]]
        .assert_eq(&result);
    }

    #[test]
    fn should_evaluate_ir_page_with_parameters() {
        let session = session_from_archive(&Archive::from(indoc! {r#"
            -- main.hop --
            page HelloWorld(name: String) {
              fn body() -> Html {
                <h1>Hello {name}!</h1>
              }
            }

            page AnotherComp() {
              fn body() -> Html {
                <p>Static content</p>
              }
            }
        "#}));

        // Test evaluating hello-world page with a name parameter
        let mut args = HashMap::new();
        args.insert(
            AttributeName::parse("name").unwrap(),
            ir::runtime::value::Value::String("Alice".into()),
        );

        let hello_world = TypeName::parse("HelloWorld").unwrap();
        let result = session
            .evaluate_page_with_values(&hello_world, args, None, false, None)
            .expect("Should evaluate successfully");

        assert!(result.contains("<h1>Hello Alice!</h1>"));

        // Test evaluating another-comp page without parameters
        let another_comp = TypeName::parse("AnotherComp").unwrap();
        let result = session
            .evaluate_page_with_values(&another_comp, HashMap::new(), None, false, None)
            .expect("Should evaluate successfully");

        assert!(result.contains("<p>Static content</p>"));

        // Test error when page doesn't exist
        let non_existent = TypeName::parse("NonExistent").unwrap();
        let result =
            session.evaluate_page_with_values(&non_existent, HashMap::new(), None, false, None);
        assert!(
            matches!(result, Err(EvaluatePageError::PageNotFound { .. })),
            "Expected PageNotFound error, got: {:?}",
            result
        );
    }
}
