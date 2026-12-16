use crate::build::{HashedFilename, annotate_config_error, compute_hashed_filenames};
use crate::project::{Project, should_skip_directory};
use anyhow::Result;
use axum::Router;
use axum::extract::{Path, Query, State as AxumState};
use axum::http::{StatusCode, header};
use axum::response::sse::{Event, KeepAlive, Sse};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::get;
use hop_config::Config;
use hop_core::{
    AssetReference, Diagnostic, DiagnosticSeverity, DocumentAnnotator, DocumentId, Session,
};
use notify_debouncer_full::notify::RecursiveMode;
use notify_debouncer_full::{DebounceEventResult, new_debouncer};
use rooted_paths::{RootContainedFilePath, RootRelativeFilePath};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeSet, HashMap};
use std::convert::Infallible;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::{Component, PathBuf};
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::net::TcpListener;
use tokio::sync::{mpsc, watch};
use tokio_stream::wrappers::ReceiverStream;

const SHELL_HTML: &str = include_str!("shell.html");
const SHELL_JS: &str = include_str!("shell.js");

pub async fn serve(project: Project, listener: TcpListener) -> Result<()> {
    let mut builder = Builder::new(project);
    let (builds, latest) = watch::channel(Arc::new(builder.build()));

    let (changes, changed) = std::sync::mpsc::channel();
    let mut debouncer = new_debouncer(
        Duration::from_millis(50),
        None,
        move |result: DebounceEventResult| {
            let _ = changes.send(result);
        },
    )?;
    debouncer.watch(builder.project.root().as_path(), RecursiveMode::Recursive)?;
    std::thread::spawn(move || {
        let _debouncer = debouncer;
        while let Ok(result) = changed.recv() {
            let results = std::iter::once(result).chain(changed.try_iter());
            if results.fold(false, |relevant, result| relevant | is_relevant(&result)) {
                builds.send_replace(Arc::new(builder.build()));
            }
        }
    });

    let app = Router::new()
        .route("/", get(index))
        .route("/{page}", get(shell))
        .route("/events", get(events))
        .route("/hop/{file}", get(module))
        .route("/assets/{file}", get(asset))
        .with_state(Arc::new(Dev { latest }));
    axum::serve(listener, app).await?;
    Ok(())
}

fn is_relevant(result: &DebounceEventResult) -> bool {
    result.as_ref().map_or(true, |events| {
        let changes = events.iter().filter(|event| !event.kind.is_access());
        changes.flat_map(|event| &event.paths).any(|path| {
            !path.components().any(|component| match component {
                Component::Normal(name) => name.to_str().is_some_and(should_skip_directory),
                _ => false,
            })
        })
    })
}

struct Dev {
    latest: watch::Receiver<Arc<Build>>,
}

struct Build {
    session: Session,
    error: Option<String>,
    css: String,
    asset_urls: Arc<HashMap<RootRelativeFilePath, String>>,
    asset_files: Arc<HashMap<HashedFilename, PathBuf>>,
}

struct Builder {
    project: Project,
    session: Session,
    documents: HashMap<RootContainedFilePath, String>,
    css: String,
    tailwind_input: Option<(String, String)>,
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
        Build {
            session: self.session.clone(),
            error,
            css: self.css.clone(),
            asset_urls: Arc::clone(&self.asset_urls),
            asset_files: Arc::clone(&self.asset_files),
        }
    }

    fn reload(&mut self) -> Result<()> {
        let session = &mut self.session;
        let documents = &mut self.documents;
        let document_ids = self.project.documents()?;
        let removed: Vec<RootContainedFilePath> = documents
            .keys()
            .filter(|document_id| !document_ids.contains(document_id))
            .cloned()
            .collect();
        for document_id in removed {
            documents.remove(&document_id);
            match document_id.extension() {
                Some("css") => session.remove_css_document(&document_id),
                _ => session.remove_hop_document(&document_id),
            }
        }
        for document_id in document_ids {
            let document = self.project.load_document(&document_id)?;
            if documents.get(&document_id) == Some(&document) {
                continue;
            }
            documents.insert(document_id.clone(), document.clone());
            match document_id.extension() {
                Some("css") => session.update_css_document(&document_id, document),
                _ => {
                    session.update_hop_document(&document_id, document);
                }
            }
        }

        let config_text = self.project.load_config()?;
        let config = Config::parse(&config_text).map_err(|error| {
            anyhow::anyhow!(
                "Configuration failed:\n{}",
                annotate_config_error(&config_text, &error)
            )
        })?;

        let mut diagnostics = session.diagnostics();
        for refs in session.asset_references().values() {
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

        let asset_paths: BTreeSet<RootRelativeFilePath> = session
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

#[derive(Serialize)]
struct Snapshot<'a> {
    css: &'a str,
    page: PageSnapshot,
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum PageSnapshot {
    Ready { url: String },
    Failed { error: String },
}

fn compile_page(build: &Build, page: &str, seed: u32) -> Result<String, String> {
    match &build.error {
        Some(error) => Err(error.clone()),
        None => build
            .session
            .compile_page_module(page, seed, Some(asset_path_rewriter(&build.asset_urls)))
            .map_err(|error| error.to_string()),
    }
}

fn snapshot(build: &Build, page: &str, seed: u32) -> String {
    let page = match compile_page(build, page, seed) {
        Err(error) => PageSnapshot::Failed { error },
        Ok(module) => {
            let mut hasher = DefaultHasher::new();
            module.hash(&mut hasher);
            PageSnapshot::Ready {
                url: format!("/hop/{page}.js?seed={seed}&v={:016x}", hasher.finish()),
            }
        }
    };
    let snapshot = Snapshot {
        css: &build.css,
        page,
    };
    serde_json::to_string(&snapshot).expect("a snapshot serializes")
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
    let links: String = pages
        .iter()
        .map(|page| format!("<li><a href=\"/{page}\">{page}</a></li>"))
        .collect();
    Html(format!(
        "<!doctype html>\n<meta charset=\"utf-8\">\n<title>hop dev</title>\n<ul>{links}</ul>\n"
    ))
}

#[derive(Deserialize)]
struct PageQuery {
    seed: Option<u32>,
}

async fn module(
    AxumState(dev): AxumState<Arc<Dev>>,
    Path(file): Path<String>,
    Query(query): Query<PageQuery>,
) -> Response {
    let content_type = (header::CONTENT_TYPE, "text/javascript; charset=utf-8");
    if file == "shell.js" {
        return ([content_type], SHELL_JS).into_response();
    }
    if let Some(source) = Session::runtime_module(&file) {
        return ([content_type], source).into_response();
    }
    let Some(page) = file.strip_suffix(".js").map(str::to_string) else {
        return (StatusCode::NOT_FOUND, "no such module").into_response();
    };
    let build = Arc::clone(&dev.latest.borrow());
    let seed = query.seed.unwrap_or(0);
    let compiled = tokio::task::spawn_blocking(move || compile_page(&build, &page, seed))
        .await
        .expect("a page compiles without panicking");
    match compiled {
        Ok(module) => ([content_type], module).into_response(),
        Err(error) => (StatusCode::NOT_FOUND, error).into_response(),
    }
}

async fn shell(Path(page): Path<String>, Query(query): Query<PageQuery>) -> Html<String> {
    let query = EventsQuery {
        page,
        seed: query.seed,
    };
    let query = serde_urlencoded::to_string(&query).expect("a query serializes");
    let event_source_url =
        serde_json::to_string(&format!("/events?{query}")).expect("a string serializes");
    let (before_event_source_url, rest) = SHELL_HTML
        .split_once("{{event_source_url}}")
        .expect("the shell has a slot for the event source URL");
    Html(format!("{before_event_source_url}{event_source_url}{rest}"))
}

#[derive(Serialize, Deserialize)]
struct EventsQuery {
    page: String,
    seed: Option<u32>,
}

async fn events(
    AxumState(dev): AxumState<Arc<Dev>>,
    Query(query): Query<EventsQuery>,
) -> impl IntoResponse {
    let (sender, receiver) = mpsc::channel::<Result<Event, Infallible>>(16);
    tokio::spawn(async move {
        let mut latest = dev.latest.clone();
        let retry = Event::default().retry(Duration::from_millis(250));
        if sender.send(Ok(retry)).await.is_err() {
            return;
        }
        let mut sent = None;
        loop {
            let build = Arc::clone(&latest.borrow_and_update());
            let (page, seed) = (query.page.clone(), query.seed.unwrap_or(0));
            let snapshot = tokio::task::spawn_blocking(move || snapshot(&build, &page, seed))
                .await
                .expect("a snapshot does not panic");
            if sent.as_ref() != Some(&snapshot) {
                let event = Event::default().data(&snapshot);
                if sender.send(Ok(event)).await.is_err() {
                    return;
                }
                sent = Some(snapshot);
            }
            tokio::select! {
                changed = latest.changed() => if changed.is_err() { return },
                () = sender.closed() => return,
            }
        }
    });
    Sse::new(ReceiverStream::new(receiver)).keep_alive(KeepAlive::default())
}

async fn asset(AxumState(dev): AxumState<Arc<Dev>>, Path(file): Path<String>) -> Response {
    let path = dev.latest.borrow().asset_files.get(file.as_str()).cloned();
    let Some(path) = path else {
        return (StatusCode::NOT_FOUND, "no such asset").into_response();
    };
    match tokio::fs::read(&path).await {
        Ok(bytes) => {
            let name = path.file_name().and_then(|name| name.to_str());
            if HashedFilename::new(name.unwrap_or_default(), &bytes).as_str() != file {
                let message = "the asset changed since the last build";
                return (StatusCode::NOT_FOUND, message).into_response();
            }
            let content_type = mime_guess::from_path(&path).first_or_octet_stream();
            ([(header::CONTENT_TYPE, content_type.to_string())], bytes).into_response()
        }
        Err(error) => (StatusCode::NOT_FOUND, error.to_string()).into_response(),
    }
}
