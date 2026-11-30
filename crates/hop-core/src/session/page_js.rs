use super::Session;
use crate::asset_path_rewriter::AssetPathRewriter;
use crate::diagnostic_severity::DiagnosticSeverity;
use crate::document::CheapString;
use crate::ir::flat_to_js::{RUNTIME, args_json, emit};
use crate::symbols::type_name::TypeName;
use std::sync::Arc;

pub(crate) const PAGE: &str = include_str!("page.js");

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
    pub fn compile_page_js(
        &self,
        page: &str,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Result<String, PageJsError> {
        let page_name = self.page_to_compile(page)?;
        let (program, pages) = self.compile_flat(Some(&page_name), asset_path_rewriter);
        let ir_page = (pages.iter())
            .find(|ir_page| ir_page.name == page_name)
            .expect("the program compiles the page");
        let mut entrypoints = vec![("body", ir_page.body)];
        entrypoints.extend(ir_page.head.map(|head| ("head", head)));
        let head = if ir_page.head.is_some() {
            "head"
        } else {
            "null"
        };
        Ok(format!(
            "{RUNTIME}\n{}\n{PAGE}\nreturn mountPage(container, args, {head}, body);\n\
             //# sourceURL=hop/{page}.js\n",
            emit(&program, &entrypoints)
        ))
    }

    pub fn random_page_args_json(&self, page: &str, seed: u32) -> Result<String, PageJsError> {
        let page_name = self.page_to_compile(page)?;
        let (program, pages) = self.compile_flat(Some(&page_name), None);
        let args = self.random_page_args(&page_name, &program, &pages, seed);
        Ok(args_json(&args))
    }

    fn page_to_compile(&self, page: &str) -> Result<TypeName, PageJsError> {
        if self.parse_errors.values().any(|errors| !errors.is_empty()) {
            return Err(PageJsError::ParseErrors);
        }
        if (self.type_errors.values().flatten())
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
        let declared = (self.typed_modules.values())
            .any(|module| (module.page_declarations().iter()).any(|decl| decl.name == page_name));
        if !declared {
            return Err(PageJsError::PageNotFound {
                page: page.to_string(),
                available: self.page_names(),
            });
        }
        Ok(page_name)
    }
}

#[cfg(test)]
mod tests {
    use super::super::test_support::session_from_archive;
    use super::*;
    use chromium_runner::Chromium;
    use expect_test::expect;
    use indoc::indoc;
    use std::time::Duration;
    use txtar::Archive;

    fn session() -> Session {
        let session = session_from_archive(&Archive::from(indoc! {r#"
            -- main.hop --
            record Item {label: String, count: Int}

            enum Kind { A, B{count: Int} }

            page Main(item: Item, items: Array[Item], kind: Kind, maybe: Option[String], flag: Bool, ratio: Float) {
              fn head() -> Html {
                <title>{item.label}</title>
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
        expect![[r#"{"item":{"label":"foo","count":38},"items":[{"label":"foo","count":50},{"label":"foo","count":86}],"kind":{"_tag":"B","count":29},"maybe":{"_tag":"Some","value":"foo"},"flag":true,"ratio":10.422261135280309}"#]].assert_eq(&args);
    }

    #[test]
    fn a_page_the_session_does_not_declare_is_not_found() {
        let error = session().compile_page_js("Other", None).unwrap_err();
        expect!["Page 'Other' not found. Available pages: Main"].assert_eq(&error.to_string());
    }

    #[test]
    fn the_js_of_a_page_renders_its_args_as_the_evaluator_does_and_unmounts_what_it_mounts() {
        if std::env::var_os("HOP_BROWSER").is_none() {
            return;
        }
        let session = session();
        let js = session.compile_page_js("Main", None).unwrap();
        let mut chromium = Chromium::start(Duration::from_millis(250));
        for seed in 0..32 {
            let args = session.random_page_args_json("Main", seed).unwrap();
            let html =
                (session.evaluate_page_with_random_values("Main", seed, None, true, None)).unwrap();
            let between = |open: &str, close: &str| {
                let start = html.find(open).unwrap() + open.len();
                html[start..start + html[start..].find(close).unwrap()].to_string()
            };
            let expected = format!(
                "{}\n{}",
                between("<title>", "</title>"),
                between("<body>", "</body>")
            );
            let shown = chromium
                .evaluate(&format!(
                    r#"(() => {{
                      const container = document.createElement("div");
                      document.body.replaceChildren(container);
                      const head = document.head.childNodes.length;
                      const page = new Function("container", "args", {})(container, {args});
                      const shown = document.title + "\n" + container.innerHTML.replaceAll("<!---->", "");
                      page.unmount();
                      if (container.childNodes.length !== 0) throw new Error("the body stays");
                      if (document.head.childNodes.length !== head) throw new Error("the head stays");
                      return shown;
                    }})()"#,
                    serde_json::to_string(&js).unwrap()
                ))
                .unwrap_or_else(|error| panic!("seed {seed}: {error}"));
            assert_eq!(shown, expected, "seed {seed}, args {args}");
        }
    }

    #[test]
    fn a_page_is_unmounted_once() {
        if std::env::var_os("HOP_BROWSER").is_none() {
            return;
        }
        let session = session();
        let js = session.compile_page_js("Main", None).unwrap();
        let args = session.random_page_args_json("Main", 0).unwrap();
        let mut chromium = Chromium::start(Duration::from_millis(250));
        let failed = chromium
            .evaluate(&format!(
                r#"(() => {{
                  const container = document.createElement("div");
                  document.body.replaceChildren(container);
                  const page = new Function("container", "args", {})(container, {args});
                  page.unmount();
                  try {{ page.unmount(); return "nothing"; }} catch (error) {{ return error.message; }}
                }})()"#,
                serde_json::to_string(&js).unwrap()
            ))
            .unwrap();
        expect!["an island is unmounted twice"].assert_eq(&failed);
    }

    fn counters() -> Session {
        let session = session_from_archive(&Archive::from(indoc! {r#"
            -- main.hop --
            fn Counter() -> Html {
              let (count, set_count) = state!(0);
              let incr_count = mut fn() {
                set_count(fn(curr) { curr + 1 })
              };
              <button on:click={incr_count}>{count.to_string()}</button>
            }

            page Main() {
              fn head() -> Html {
                <Counter/>
              }
              fn body() -> Html {
                <Counter/>
              }
            }
        "#}));
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        session
    }

    #[test]
    fn a_page_whose_body_fails_to_mount_leaves_no_head() {
        if std::env::var_os("HOP_BROWSER").is_none() {
            return;
        }
        let js = counters().compile_page_js("Main", None).unwrap();
        let mut chromium = Chromium::start(Duration::from_millis(250));
        let shown = chromium
            .evaluate(&format!(
                r#"(() => {{
                  const before = document.head.childNodes.length;
                  const container = {{
                    append() {{ throw new Error("the body fails"); }},
                    addEventListener() {{}},
                  }};
                  let error = "nothing";
                  try {{
                    new Function("container", "args", {})(container, {{}});
                  }} catch (thrown) {{
                    error = thrown.message;
                  }}
                  return error + "," + (document.head.childNodes.length - before);
                }})()"#,
                serde_json::to_string(&js).unwrap()
            ))
            .unwrap();
        assert_eq!(shown, "the body fails,0");
    }
}
