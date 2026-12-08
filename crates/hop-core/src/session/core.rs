use super::format_error::FormatError;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::asset_reference::AssetReference;
use crate::config::TargetLanguage;
use crate::css;
use crate::css_error::CssError;
use crate::definition_link::DefinitionLink;
use crate::dependency_graph::DependencyGraph;
use crate::document::{CheapString, Document, DocumentPosition, PositionEncoding};
use crate::document_id::DocumentId;
use crate::hop::format;
use crate::hop::parsing::{ParseError, ParsedModule, parse};
use crate::hop::typing::{
    Export, Modifier, PRELUDE_SOURCE, TypeError, TypeRegistry, TypedModule, typecheck,
};
use crate::hover_annotation::HoverAnnotation;
use crate::ir::flat_program::FlatProgram;
use crate::ir::ir_page::IrPage;
use crate::ir::ir_test::IrTests;
use crate::ir::{
    DocumentShell, TailwindInjection, flat_to_writer, optimize_flat, transpile, typed_to_flat,
};
use crate::root_contained_file_path::RootContainedFilePath;
use crate::symbols::type_name::TypeName;
use std::collections::{BTreeSet, HashMap};
use std::sync::Arc;

#[derive(Debug, Clone)]
pub struct Session {
    pub(super) dependency_graph: DependencyGraph<DocumentId>,
    pub(super) documents: HashMap<DocumentId, Document>,
    pub(super) css_documents: HashMap<DocumentId, Document>,
    pub(super) css_errors: HashMap<DocumentId, Vec<CssError>>,
    pub(super) parse_errors: HashMap<DocumentId, Vec<ParseError>>,
    pub(super) parsed_modules: HashMap<DocumentId, ParsedModule>,
    pub(super) exports: HashMap<DocumentId, HashMap<CheapString, Export>>,
    pub(super) type_registry: TypeRegistry,
    pub(super) type_errors: HashMap<DocumentId, Vec<TypeError>>,
    pub(super) hover_annotations: HashMap<DocumentId, Vec<HoverAnnotation>>,
    pub(super) definition_links: HashMap<DocumentId, Vec<DefinitionLink>>,
    pub(super) asset_references: HashMap<DocumentId, Vec<AssetReference>>,
    pub(super) typed_modules: HashMap<DocumentId, TypedModule>,
}

impl Default for Session {
    fn default() -> Self {
        Self::new()
    }
}

impl Session {
    pub fn new() -> Self {
        let mut session = Session {
            dependency_graph: DependencyGraph::default(),
            documents: HashMap::new(),
            css_documents: HashMap::new(),
            css_errors: HashMap::new(),
            parse_errors: HashMap::new(),
            parsed_modules: HashMap::new(),
            exports: HashMap::new(),
            type_registry: TypeRegistry::default(),
            type_errors: HashMap::new(),
            hover_annotations: HashMap::new(),
            definition_links: HashMap::new(),
            asset_references: HashMap::new(),
            typed_modules: HashMap::new(),
        };
        session.update_module(&DocumentId::Prelude, PRELUDE_SOURCE.to_string());
        session
    }

    /// Update or add a hop document to the session.
    ///
    /// This parses the document, updates the dependency graph, and re-typechecks
    /// the module along with any modules that depend on it (directly or transitively).
    ///
    /// Returns the ids of all documents that were re-typechecked.
    pub fn update_hop_document(
        &mut self,
        path: &RootContainedFilePath,
        text: String,
    ) -> Vec<RootContainedFilePath> {
        (self
            .update_module(&DocumentId::Project(path.clone()), text)
            .into_iter())
        .filter_map(|document_id| match document_id {
            DocumentId::Project(path) => Some(path),
            DocumentId::Prelude => None,
        })
        .collect()
    }

    fn update_module(&mut self, document_id: &DocumentId, text: String) -> Vec<DocumentId> {
        let document = Document::new(document_id.clone(), text);
        // Store the document
        self.documents.insert(document_id.clone(), document.clone());

        // Parse the document
        let parse_errors = self.parse_errors.entry(document_id.clone()).or_default();
        parse_errors.clear();
        let parsed_module = parse(document, parse_errors);

        // Get all modules that this module depends on
        let module_dependencies = parsed_module
            .import_declarations()
            .map(|import_node| import_node.module_name.document_id())
            .collect::<BTreeSet<DocumentId>>();

        // Store the parsed module
        self.parsed_modules
            .insert(document_id.clone(), parsed_module);

        // Typecheck the module along with all dependent modules (grouped
        // into strongly connected components).
        self.dependency_graph
            .set_dependencies(document_id.clone(), module_dependencies);
        let grouped_modules = self.dependency_graph.dependent_sccs(document_id);
        for names in &grouped_modules {
            let modules = names
                .iter()
                .filter_map(|name| self.parsed_modules.get_key_value(name))
                .collect::<Vec<_>>();
            typecheck(
                &modules,
                &mut self.exports,
                &mut self.type_registry,
                &mut self.typed_modules,
                &mut self.type_errors,
                &mut self.hover_annotations,
                &mut self.definition_links,
                &mut self.asset_references,
            );
        }

        // Return the ids of all documents that were re-typechecked
        grouped_modules.into_iter().flatten().collect()
    }

    /// Remove a hop document from the session.
    ///
    /// This cleans up all state associated with the document and re-typechecks
    /// any modules that depended on it (since their imports are now broken).
    pub fn remove_hop_document(&mut self, path: &RootContainedFilePath) {
        let document_id = &DocumentId::Project(path.clone());
        // Remove document and parsed state
        self.documents.remove(document_id);
        self.parse_errors.remove(document_id);
        self.parsed_modules.remove(document_id);
        self.exports.remove(document_id);
        self.type_registry.remove_module(document_id);
        self.type_errors.remove(document_id);
        self.hover_annotations.remove(document_id);
        self.asset_references.remove(document_id);
        self.typed_modules.remove(document_id);

        // Clear the module's dependencies but keep the node so that its
        // dependents are still found and re-typechecked.
        self.dependency_graph
            .set_dependencies(document_id.clone(), BTreeSet::new());
        let grouped_modules = self.dependency_graph.dependent_sccs(document_id);

        // Re-typecheck dependent modules (they now have broken imports)
        for names in grouped_modules {
            let modules = names
                .iter()
                .filter_map(|name| self.parsed_modules.get_key_value(name))
                .collect::<Vec<_>>();
            if !modules.is_empty() {
                typecheck(
                    &modules,
                    &mut self.exports,
                    &mut self.type_registry,
                    &mut self.typed_modules,
                    &mut self.type_errors,
                    &mut self.hover_annotations,
                    &mut self.definition_links,
                    &mut self.asset_references,
                );
            }
        }
    }

    /// Remove a CSS document from the session.
    pub fn remove_css_document(&mut self, path: &RootContainedFilePath) {
        let document_id = &DocumentId::Project(path.clone());
        self.css_documents.remove(document_id);
        self.css_errors.remove(document_id);
        self.asset_references.remove(document_id);
    }

    /// Update or add a CSS document to the session.
    pub fn update_css_document(&mut self, path: &RootContainedFilePath, text: String) {
        let document_id = &DocumentId::Project(path.clone());
        let document = Document::new(document_id.clone(), text);
        let css_errors = self.css_errors.entry(document_id.clone()).or_default();
        css_errors.clear();
        let asset_references = self
            .asset_references
            .entry(document_id.clone())
            .or_default();
        asset_references.clear();
        css::scan_for_asset_references(&document, asset_references, css_errors);
        self.css_documents.insert(document_id.clone(), document);
    }

    pub fn asset_references(&self) -> &HashMap<DocumentId, Vec<AssetReference>> {
        &self.asset_references
    }

    /// Returns the CSS document with asset paths rewritten, or `None` if
    /// there is no CSS document with the given id.
    pub fn compile_css_document(
        &self,
        document_id: &DocumentId,
        asset_path_rewriter: Arc<dyn AssetPathRewriter>,
    ) -> Option<String> {
        let css = self.css_documents.get(document_id)?;
        Some(css::rewrite_asset_paths(css, asset_path_rewriter))
    }

    /// Returns the formatted source code for a hop document.
    ///
    /// Returns an error if the document doesn't exist or has parse errors.
    pub fn format_hop_document(&self, document_id: &DocumentId) -> Result<String, FormatError> {
        let module = self
            .parsed_modules
            .get(document_id)
            .ok_or_else(|| FormatError::DocumentNotFound(document_id.clone()))?;

        if self
            .parse_errors
            .get(document_id)
            .is_some_and(|errors| !errors.is_empty())
        {
            return Err(FormatError::HasParseErrors(document_id.clone()));
        }

        Ok(format(module))
    }

    /// Returns the text of every hop document concatenated into a single string.
    pub fn sources(&self) -> String {
        let prelude = DocumentId::Prelude;
        self.documents
            .iter()
            .filter(|(document_id, _)| **document_id != prelude)
            .map(|(_, doc)| doc.as_str())
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Resolve an editor's line and column in a document to a position.
    /// None if the document is unknown or the position is outside its text.
    pub fn position(
        &self,
        document_id: &DocumentId,
        encoding: PositionEncoding,
        line: usize,
        column: usize,
    ) -> Option<DocumentPosition> {
        self.documents
            .get(document_id)?
            .position(encoding, line, column)
    }

    /// Compile all typed modules to source code for the given target language.
    pub fn transpile(
        &self,
        target: TargetLanguage,
        css_link_href: &str,
        js_script_src: Option<&str>,
        skip_optimization: bool,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> String {
        let shell = DocumentShell::new(
            Some(TailwindInjection::Link {
                href: css_link_href,
            }),
            js_script_src,
        );
        let (flat, pages) = self.compile_flat(None, asset_path_rewriter);
        let flat = if skip_optimization {
            flat
        } else {
            optimize_flat(flat)
        };
        let writer = flat_to_writer(flat, &pages, Some(&shell));

        transpile(target, &writer)
    }

    pub(crate) fn compile_flat(
        &self,
        page: Option<&TypeName>,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> (FlatProgram, Vec<IrPage>) {
        // Sorted by module for a deterministic order.
        let mut document_ids: Vec<_> = self.typed_modules.keys().collect();
        document_ids.sort();
        let pages: Vec<_> = document_ids
            .iter()
            .flat_map(|id| self.typed_modules[*id].page_declarations())
            .filter(|decl| page.is_none_or(|name| decl.name == *name))
            .cloned()
            .collect();
        let functions: Vec<_> = document_ids
            .iter()
            .flat_map(|id| {
                self.typed_modules[*id]
                    .function_declarations()
                    .iter()
                    .map(move |decl| (*id, decl))
            })
            .collect();
        // Only the functions the selected pages reach are compiled, so a
        // build of one page holds what that page actually needs.
        let (program, pages, _) = typed_to_flat(
            pages,
            &[],
            &functions,
            &self.type_registry,
            asset_path_rewriter,
        );
        (program, pages)
    }

    /// Compile every test, or those of `module` if it is given, and of those
    /// the tests called `name` if it is given, with the functions they reach.
    /// A test is a test fn without parameters: one with parameters is for
    /// tests to call.
    pub(super) fn compile_tests(
        &self,
        module: Option<&DocumentId>,
        name: Option<&str>,
    ) -> (FlatProgram, IrTests) {
        // Sorted by module for a deterministic order.
        let mut document_ids: Vec<_> = self.typed_modules.keys().collect();
        document_ids.sort();
        let functions: Vec<_> = document_ids
            .iter()
            .flat_map(|id| {
                self.typed_modules[*id]
                    .function_declarations()
                    .iter()
                    .map(move |decl| (*id, decl))
            })
            .collect();
        let tests: Vec<_> = functions
            .iter()
            .filter(|(id, decl)| {
                decl.modifier == Modifier::Test
                    && decl.params.is_empty()
                    && decl.rest_param.is_none()
                    && module.is_none_or(|module| *id == module)
                    && name.is_none_or(|name| decl.name.as_str() == name)
            })
            .map(|(id, decl)| (*id, &decl.name))
            .collect();
        let (program, _, tests) =
            typed_to_flat(Vec::new(), &tests, &functions, &self.type_registry, None);
        (program, tests)
    }

    /// Return the names of every page declared across all modules, sorted.
    pub fn page_names(&self) -> Vec<String> {
        let mut names: Vec<String> = self
            .typed_modules
            .values()
            .flat_map(|module| module.page_declarations())
            .map(|page| page.name.to_string())
            .collect();
        names.sort();
        names
    }
}

#[cfg(test)]
mod tests {
    use super::super::test_support::session_from_archive;
    use super::*;
    use crate::document_annotator::DocumentAnnotator;
    use crate::root_contained_file_path::RootContainedFilePath;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use txtar::Archive;

    fn check_diagnostics(session: &Session, expected: Expect) {
        let output = DocumentAnnotator::new()
            .with_location()
            .annotate(session.diagnostics())
            .render();

        expected.assert_eq(&output);
    }

    #[test]
    fn a_project_file_at_the_path_of_the_prelude_is_an_ordinary_module() {
        let mut session = session_from_archive(&Archive::from(indoc! {r#"
            -- hop/prelude.hop --
            impl Int {
              pub fn half(self) -> Int
            }

            -- main.hop --
            pub fn label(n: Int) -> String {
              n.to_string()
            }
        "#}));
        check_diagnostics(
            &session,
            expect![[r#"
            Int is declared in another module and cannot have an impl here
              --> hop/prelude.hop (line 1, col 6)
            1 | impl Int {
              |      ^^^
        "#]],
        );
        session.remove_hop_document(&RootContainedFilePath::new("hop/prelude.hop").unwrap());
        check_diagnostics(&session, expect![[r#""#]]);
    }

    #[test]
    fn should_report_import_cycle_errors() {
        let mut session = session_from_archive(&Archive::from(indoc! {r#"
            -- a.hop --
            import b::BComp
            pub render fn AComp() -> Html {
              <BComp />
            }

            -- b.hop --
            import a::AComp
            pub render fn BComp() -> Html {
              <AComp />
            }

            -- c.hop --
            import a::AComp
            render fn CComp() -> Html {
              <AComp />
            }
        "#}));
        check_diagnostics(
            &session,
            expect![[r#"
                Import cycle: a.hop imports from b which creates a dependency cycle: a.hop → b.hop → a.hop
                  --> a.hop (line 1, col 8)
                1 | import b::BComp
                  |        ^^^^^^^^

                Import cycle: b.hop imports from a which creates a dependency cycle: a.hop → b.hop → a.hop
                  --> b.hop (line 1, col 8)
                1 | import a::AComp
                  |        ^^^^^^^^
            "#]],
        );
        // Resolve cycle
        session.update_hop_document(
            &RootContainedFilePath::new("a.hop").unwrap(),
            indoc! {r#"
                    pub render fn AComp() -> Html {
                      <></>
                    }
                "#}
            .to_string(),
        );
        // Type errors should now be empty
        check_diagnostics(&session, expect![""]);
    }

    #[test]
    fn should_report_import_cycle_errors_for_large_cycles() {
        let mut session = session_from_archive(&Archive::from(indoc! {r#"
            -- a.hop --
            import b::BComp
            pub render fn AComp() -> Html {
              <BComp />
            }

            -- b.hop --
            import c::CComp
            pub render fn BComp() -> Html {
              <CComp />
            }

            -- c.hop --
            import d::DComp
            pub render fn CComp() -> Html {
              <DComp />
            }

            -- d.hop --
            import a::AComp
            pub render fn DComp() -> Html {
              <AComp />
            }
        "#}));
        check_diagnostics(
            &session,
            expect![[r#"
                Import cycle: a.hop imports from b which creates a dependency cycle: a.hop → b.hop → c.hop → d.hop → a.hop
                  --> a.hop (line 1, col 8)
                1 | import b::BComp
                  |        ^^^^^^^^

                Import cycle: b.hop imports from c which creates a dependency cycle: a.hop → b.hop → c.hop → d.hop → a.hop
                  --> b.hop (line 1, col 8)
                1 | import c::CComp
                  |        ^^^^^^^^

                Import cycle: c.hop imports from d which creates a dependency cycle: a.hop → b.hop → c.hop → d.hop → a.hop
                  --> c.hop (line 1, col 8)
                1 | import d::DComp
                  |        ^^^^^^^^

                Import cycle: d.hop imports from a which creates a dependency cycle: a.hop → b.hop → c.hop → d.hop → a.hop
                  --> d.hop (line 1, col 8)
                1 | import a::AComp
                  |        ^^^^^^^^
            "#]],
        );
        // Resolve cycle
        session.update_hop_document(
            &RootContainedFilePath::new("c.hop").unwrap(),
            indoc! {r#"
                    pub render fn CComp() -> Html {
                      <></>
                    }
                "#}
            .to_string(),
        );
        // Type errors should now be empty
        check_diagnostics(&session, expect![""]);
        // Introduce new cycle a → b → a
        session.update_hop_document(
            &RootContainedFilePath::new("b.hop").unwrap(),
            indoc! {r#"
                    import a::AComp
                    pub render fn BComp() -> Html {
                      <AComp />
                    }
                "#}
            .to_string(),
        );
        check_diagnostics(
            &session,
            expect![[r#"
                Import cycle: a.hop imports from b which creates a dependency cycle: a.hop → b.hop → a.hop
                  --> a.hop (line 1, col 8)
                1 | import b::BComp
                  |        ^^^^^^^^

                Import cycle: b.hop imports from a which creates a dependency cycle: a.hop → b.hop → a.hop
                  --> b.hop (line 1, col 8)
                1 | import a::AComp
                  |        ^^^^^^^^
            "#]],
        );
        // Resolve cycle
        session.update_hop_document(
            &RootContainedFilePath::new("b.hop").unwrap(),
            indoc! {r#"
                    pub render fn BComp() -> Html {
                      <></>
                    }
                "#}
            .to_string(),
        );
        // Type errors should now be empty
        check_diagnostics(&session, expect![""]);
    }

    #[test]
    fn should_report_type_error_when_imported_module_is_removed() {
        let mut session = session_from_archive(&Archive::from(indoc! {r#"
            -- components.hop --
            pub render fn HelloWorld() -> Html {
              <h1>Hello World</h1>
            }

            -- main.hop --
            import components::HelloWorld

            render fn Main() -> Html {
              <HelloWorld />
            }
        "#}));

        // No type errors initially
        check_diagnostics(&session, expect![""]);

        // Remove the components module
        session.remove_hop_document(&RootContainedFilePath::new("components.hop").unwrap());

        // Now main should have a type error about the missing import
        check_diagnostics(
            &session,
            expect![[r#"
                Module components was not found
                  --> main.hop (line 1, col 8)
                1 | import components::HelloWorld
                  |        ^^^^^^^^^^^^^^^^^^^^^^

                Function HelloWorld is not defined
                  --> main.hop (line 4, col 4)
                4 |   <HelloWorld />
                  |    ^^^^^^^^^^
            "#]],
        );

        // Add the module back
        session.update_hop_document(
            &RootContainedFilePath::new("components.hop").unwrap(),
            indoc! {r#"
                    render fn HelloWorld() -> Html {
                      <h1>Hello World</h1>
                    }
                "#}
            .to_string(),
        );

        // Type errors should now be resolved
        check_diagnostics(
            &session,
            expect![[r#"
                HelloWorld from module components is not public
                  --> main.hop (line 1, col 20)
                1 | import components::HelloWorld
                  |                    ^^^^^^^^^^

                Function HelloWorld is not defined
                  --> main.hop (line 4, col 4)
                4 |   <HelloWorld />
                  |    ^^^^^^^^^^
            "#]],
        );
    }
}
