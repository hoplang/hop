use std::fmt::Write as _;

use crate::build::annotate_config_error;
use crate::hashed_filename::{HashedFilename, compute_hashed_filenames};
use crate::project::{Project, should_skip_directory};
use anyhow::Result;
use axum::Router;
use axum::body::Bytes;
use axum::extract::{Path, Query, Request, State as AxumState};
use axum::http::{StatusCode, header};
use axum::response::sse::{Event, KeepAlive, Sse};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::get;
use hop_config::Config;
use hop_core::{
    AssetReference, DevPage, Diagnostic, DiagnosticSeverity, DocumentAnnotator, DocumentId,
    DocumentShell, Session,
};
use moka::sync::Cache;
use notify_debouncer_full::notify::RecursiveMode;
use notify_debouncer_full::{DebounceEventResult, new_debouncer};
use rooted_paths::{RootContainedFilePath, RootRelativeFilePath};
use serde::Deserialize;
use std::collections::{BTreeSet, HashMap};
use std::convert::Infallible;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::PathBuf;
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::net::TcpListener;
use tokio::sync::watch;
use tokio_stream::StreamExt;
use tokio_stream::wrappers::WatchStream;
use tower::ServiceExt;
use tower_http::services::ServeFile;

const SHELL_JS: &str = include_str!("shell.js");
const SHELL_SRC: &str = "/hop/shell.js";
const CACHE_IDLE: Duration = Duration::from_secs(60);
const IMMUTABLE: &str = "public, max-age=31536000, immutable";

pub async fn serve(project: Project, listener: TcpListener) -> Result<()> {
    let mut builder = Builder::new(project);
    let root = builder.project.root().as_path().to_path_buf();
    let (builds, latest) = watch::channel(Arc::new(builder.build()));

    let mut debouncer = new_debouncer(Duration::from_millis(50), None, {
        let root = root.clone();
        move |result: DebounceEventResult| {
            if is_relevant(&root, &result) {
                builds.send_replace(Arc::new(builder.build()));
            }
        }
    })?;
    debouncer.watch(&root, RecursiveMode::Recursive)?;

    let app = Router::new()
        .route("/", get(index))
        .route("/{page}", get(page))
        .route("/events", get(events))
        .route("/hop/styles.css", get(styles))
        .route("/hop/{file}", get(module))
        .route("/assets/{file}", get(asset))
        .with_state(Arc::new(Dev {
            latest,
            pages: Cache::builder().time_to_idle(CACHE_IDLE).build(),
            modules: Cache::builder().time_to_idle(CACHE_IDLE).build(),
        }));
    axum::serve(listener, app).await?;
    Ok(())
}

fn is_relevant(root: &std::path::Path, result: &DebounceEventResult) -> bool {
    result.as_ref().map_or(true, |events| {
        let changes = events.iter().filter(|event| !event.kind.is_access());
        changes.flat_map(|event| &event.paths).any(|path| {
            let path = path.strip_prefix(root).unwrap_or(path);
            !path
                .iter()
                .any(|name| name.to_str().is_some_and(should_skip_directory))
        })
    })
}

struct Dev {
    latest: watch::Receiver<Arc<Build>>,
    pages: Cache<PageKey, Rendered>,
    modules: Cache<String, Bytes>,
}

#[derive(PartialEq, Eq, Hash)]
struct PageKey {
    version: u64,
    page: String,
    seed: u32,
}

#[derive(Clone)]
enum Rendered {
    Page {
        html: Bytes,
        module: Option<(String, Bytes)>,
    },
    Failed {
        html: Bytes,
    },
}

struct Build {
    session: Session,
    error: Option<String>,
    version: u64,
    css: String,
    css_url: String,
    asset_urls: Arc<HashMap<RootRelativeFilePath, String>>,
    asset_files: Arc<HashMap<HashedFilename, PathBuf>>,
}

struct Builder {
    project: Project,
    session: Session,
    documents: HashMap<RootContainedFilePath, String>,
    css: String,
    tailwind_input: Option<(String, String)>,
    version: u64,
    asset_urls: Arc<HashMap<RootRelativeFilePath, String>>,
    asset_files: Arc<HashMap<HashedFilename, PathBuf>>,
}

impl Builder {
    fn new(project: Project) -> Builder {
        Builder {
            project,
            session: Session::new(),
            documents: HashMap::new(),
            css: String::new(),
            tailwind_input: None,
            version: 0,
            asset_urls: Arc::default(),
            asset_files: Arc::default(),
        }
    }

    fn build(&mut self) -> Build {
        let start = Instant::now();
        let error = self.reload().err().map(|error| format!("{error:#}"));
        match &error {
            Some(error) => eprintln!("{error}"),
            None => println!("  rebuilt in {} ms", start.elapsed().as_millis()),
        }
        self.version += 1;
        let mut hasher = DefaultHasher::new();
        self.css.hash(&mut hasher);
        Build {
            session: self.session.clone(),
            error,
            version: self.version,
            css: self.css.clone(),
            css_url: format!("/hop/styles.css?v={:016x}", hasher.finish()),
            asset_urls: Arc::clone(&self.asset_urls),
            asset_files: Arc::clone(&self.asset_files),
        }
    }

    fn reload(&mut self) -> Result<()> {
        let document_ids = self.project.documents()?;
        let removed = self
            .documents
            .extract_if(|document_id, _| !document_ids.contains(document_id));
        for (document_id, _) in removed {
            match document_id.extension() {
                Some("css") => self.session.remove_css_document(&document_id),
                Some("hop") => self.session.remove_hop_document(&document_id),
                _ => {}
            }
        }
        for document_id in document_ids {
            let document = self.project.load_document(&document_id)?;
            if self.documents.get(&document_id) == Some(&document) {
                continue;
            }
            self.documents.insert(document_id.clone(), document.clone());
            match document_id.extension() {
                Some("css") => self.session.update_css_document(&document_id, document),
                Some("hop") => {
                    self.session.update_hop_document(&document_id, document);
                }
                _ => {}
            }
        }

        let config_text = self.project.load_config()?;
        let config = Config::parse(&config_text).map_err(|error| {
            anyhow::anyhow!(
                "Configuration failed:\n{}",
                annotate_config_error(&config_text, &error)
            )
        })?;

        let mut diagnostics = self.session.diagnostics();
        for refs in self.session.asset_references().values() {
            diagnostics.extend(
                refs.iter()
                    .filter(|asset_ref| !self.project.root().resolve(asset_ref.path()).is_file())
                    .map(AssetReference::not_found),
            );
        }
        if diagnostics
            .iter()
            .any(|d| d.severity() == DiagnosticSeverity::Error)
        {
            anyhow::bail!("Compilation failed:\n{}", annotate(diagnostics));
        }

        let asset_paths: BTreeSet<RootRelativeFilePath> = self
            .session
            .asset_references()
            .values()
            .flatten()
            .map(|asset_ref| asset_ref.path().clone())
            .collect();
        let hashed_filenames = compute_hashed_filenames(&asset_paths, &self.project)?;
        self.asset_files = Arc::new(
            hashed_filenames
                .iter()
                .map(|(path, name)| (name.clone(), self.project.root().resolve(path)))
                .collect(),
        );
        self.asset_urls = Arc::new(
            hashed_filenames
                .into_iter()
                .map(|(path, name)| (path, format!("/assets/{}", name.as_str())))
                .collect(),
        );

        match config.css_input_path() {
            Some(css_input) => {
                let css = self
                    .session
                    .compile_css_document(
                        &DocumentId::Project(css_input.clone()),
                        asset_path_rewriter(&self.asset_urls),
                    )
                    .ok_or_else(|| {
                        let path = self.project.root().resolve(css_input);
                        anyhow::anyhow!("CSS document {path:?} not found")
                    })?;
                let input = (css, self.session.sources());
                if self.tailwind_input.as_ref() != Some(&input) {
                    self.css = crate::bundlers::tailwind::compile_css(&input.0, &input.1)?;
                    self.tailwind_input = Some(input);
                }
            }
            None => {
                self.css = String::new();
                self.tailwind_input = None;
            }
        }
        Ok(())
    }
}

fn render(dev: &Dev, build: &Build, page: &str, seed: u32) -> Rendered {
    let key = PageKey {
        version: build.version,
        page: page.to_string(),
        seed,
    };
    let rendered = dev.pages.get_with(key, || {
        let rendered = match &build.error {
            Some(error) => Err(error.clone()),
            None => build
                .session
                .render_dev_page(
                    page,
                    seed,
                    &build.css_url,
                    SHELL_SRC,
                    Some(asset_path_rewriter(&build.asset_urls)),
                )
                .map_err(|error| error.to_string()),
        };
        match rendered {
            Ok(DevPage { html, module }) => Rendered::Page {
                html: Bytes::from(html),
                module: module.map(|(path, source)| (path, Bytes::from(source))),
            },
            Err(error) => {
                let shell = DocumentShell::new(Some(&build.css_url), Some(SHELL_SRC), None);
                let error = serde_json::to_string(&error)
                    .expect("an error serializes")
                    .replace('<', "\\u003c");
                Rendered::Failed {
                    html: Bytes::from(format!(
                        "{}{}<script type=\"application/json\" id=\"hop-error\">{error}</script>{}",
                        shell.before_head, shell.after_head, shell.after_body
                    )),
                }
            }
        }
    });
    if let Rendered::Page {
        module: Some((path, source)),
        ..
    } = &rendered
    {
        dev.modules.insert(path.clone(), source.clone());
    }
    rendered
}

fn asset_path_rewriter(
    asset_urls: &Arc<HashMap<RootRelativeFilePath, String>>,
) -> Arc<dyn hop_core::AssetPathRewriter> {
    let asset_urls = Arc::clone(asset_urls);
    Arc::new(move |path: &RootRelativeFilePath| asset_urls[path].clone())
}

fn annotate(diagnostics: impl IntoIterator<Item = Diagnostic>) -> String {
    let mut annotator = DocumentAnnotator::new()
        .with_severity_label()
        .with_lines_before(1)
        .with_location();
    annotator.annotate(diagnostics);
    annotator.render()
}

async fn index(AxumState(dev): AxumState<Arc<Dev>>) -> Html<String> {
    let pages = dev.latest.borrow().session.page_names();
    let mut links = String::new();
    for page in &pages {
        write!(links, "<li><a href=\"/{page}\">{page}</a></li>").unwrap();
    }
    Html(format!(
        "<!doctype html>\n<meta charset=\"utf-8\">\n<title>hop dev</title>\n<ul>{links}</ul>\n"
    ))
}

async fn module(AxumState(dev): AxumState<Arc<Dev>>, Path(file): Path<String>) -> Response {
    let content_type = (header::CONTENT_TYPE, "text/javascript; charset=utf-8");
    if file == "shell.js" {
        return ([content_type], SHELL_JS).into_response();
    }
    if let Some(source) = Session::runtime_module(&file) {
        return ([content_type], source).into_response();
    }
    match dev.modules.get(&format!("hop/{file}")) {
        Some(source) => {
            let immutable = (header::CACHE_CONTROL, IMMUTABLE);
            ([content_type, immutable], source).into_response()
        }
        None => (StatusCode::NOT_FOUND, "no such module").into_response(),
    }
}

#[derive(Deserialize)]
struct PageQuery {
    #[serde(default)]
    seed: u32,
}

async fn page(
    AxumState(dev): AxumState<Arc<Dev>>,
    Path(page): Path<String>,
    Query(query): Query<PageQuery>,
) -> Response {
    let build = Arc::clone(&dev.latest.borrow());
    let rendered = tokio::task::spawn_blocking(move || render(&dev, &build, &page, query.seed))
        .await
        .expect("a render does not panic");
    let no_cache = [(header::CACHE_CONTROL, "no-cache")];
    match rendered {
        Rendered::Page { html, .. } => (no_cache, Html(html)).into_response(),
        Rendered::Failed { html } => {
            (StatusCode::INTERNAL_SERVER_ERROR, no_cache, Html(html)).into_response()
        }
    }
}

async fn events(AxumState(dev): AxumState<Arc<Dev>>) -> impl IntoResponse {
    let retry = Event::default().retry(Duration::from_millis(250));
    let builds = WatchStream::new(dev.latest.clone())
        .map(|build| Event::default().data(build.version.to_string()));
    let events = tokio_stream::once(retry).chain(builds);
    Sse::new(events.map(Ok::<_, Infallible>)).keep_alive(KeepAlive::default())
}

async fn styles(AxumState(dev): AxumState<Arc<Dev>>) -> Response {
    let css = dev.latest.borrow().css.clone();
    ([(header::CONTENT_TYPE, "text/css; charset=utf-8")], css).into_response()
}

async fn asset(
    AxumState(dev): AxumState<Arc<Dev>>,
    Path(file): Path<String>,
    request: Request,
) -> Response {
    let path = dev.latest.borrow().asset_files.get(file.as_str()).cloned();
    let Some(path) = path else {
        return (StatusCode::NOT_FOUND, "no such asset").into_response();
    };
    let Ok(response) = ServeFile::new(path).oneshot(request).await;
    response.into_response()
}
