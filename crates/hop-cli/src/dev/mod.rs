use crate::build::compute_hashed_filenames;
use crate::project::{Project, should_skip_directory};
use anyhow::Result;
use axum::Router;
use axum::extract::{Path, Query, State as AxumState};
use axum::http::{HeaderMap, StatusCode, header};
use axum::response::sse::{Event, KeepAlive, Sse};
use axum::response::{Html, IntoResponse, Response};
use axum::routing::get;
use hop_core::{
    AssetReference, Config, Diagnostic, DiagnosticSeverity, DocumentAnnotator,
    RootContainedFilePath, RootRelativeFilePath, Session,
};
use notify_debouncer_full::notify::RecursiveMode;
use notify_debouncer_full::{DebounceEventResult, new_debouncer};
use serde::{Deserialize, Serialize};
use serde_json::value::RawValue;
use std::collections::{BTreeSet, HashMap};
use std::convert::Infallible;
use std::hash::{DefaultHasher, Hash, Hasher};
use std::path::{Component, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tailwind_runner::TailwindRunner;
use tokio::net::TcpListener;
use tokio::sync::{mpsc, watch};
use tokio_stream::wrappers::ReceiverStream;

const SHELL_HTML: &str = include_str!("shell.html");
const SHELL_JS: &str = include_str!("shell.js");

pub async fn serve(project: Project, listener: TcpListener) -> Result<()> {
    let dev = Arc::new(Dev {
        project,
        state: Mutex::new(State::default()),
        generation: watch::Sender::new(0),
    });
    dev.rebuild();

    let (changes, mut changed) = mpsc::unbounded_channel();
    let mut debouncer = new_debouncer(
        Duration::from_millis(50),
        None,
        move |result: DebounceEventResult| {
            let _ = changes.send(result);
        },
    )?;
    debouncer.watch(dev.project.root().as_path(), RecursiveMode::Recursive)?;
    let watching = Arc::clone(&dev);
    tokio::spawn(async move {
        let _debouncer = debouncer;
        while let Some(result) = changed.recv().await {
            let relevant = result.map_or(true, |events| {
                let changes = events.iter().filter(|event| !event.kind.is_access());
                (changes.flat_map(|event| &event.paths)).any(|path| {
                    !path.components().any(|component| match component {
                        Component::Normal(name) => name.to_str().is_some_and(should_skip_directory),
                        _ => false,
                    })
                })
            });
            if relevant {
                let dev = Arc::clone(&watching);
                let _ = tokio::task::spawn_blocking(move || dev.rebuild()).await;
            }
        }
    });

    let app = Router::new()
        .route("/", get(index))
        .route("/{page}", get(shell))
        .route("/events", get(events))
        .route("/assets/{file}", get(asset))
        .with_state(dev);
    axum::serve(listener, app).await?;
    Ok(())
}

struct Dev {
    project: Project,
    state: Mutex<State>,
    generation: watch::Sender<u64>,
}

#[derive(Default)]
struct State {
    session: Session,
    documents: HashMap<RootContainedFilePath, String>,
    error: Option<String>,
    css: String,
    tailwind_input: Option<(String, String)>,
    asset_urls: Arc<HashMap<RootRelativeFilePath, String>>,
    asset_files: HashMap<String, PathBuf>,
}

impl Dev {
    fn rebuild(&self) {
        let start = Instant::now();
        let mut state = self
            .state
            .lock()
            .expect("no thread panics holding the state");
        state.error = self
            .reload(&mut state)
            .err()
            .map(|error| format!("{error:#}"));
        match &state.error {
            Some(error) => eprintln!("{error}"),
            None => println!("  rebuilt in {} ms", start.elapsed().as_millis()),
        }
        drop(state);
        self.generation.send_modify(|generation| *generation += 1);
    }

    fn reload(&self, state: &mut State) -> Result<()> {
        let session = &mut state.session;
        let documents = &mut state.documents;
        let document_ids = self.project.documents()?;
        let removed: Vec<RootContainedFilePath> = (documents.keys())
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
            if documents.get(&document_id).map(String::as_str) == Some(document.as_str()) {
                continue;
            }
            documents.insert(document_id.clone(), document.as_str().to_string());
            match document_id.extension() {
                Some("css") => session.update_css_document(&document_id, document),
                _ => {
                    session.update_hop_document(&document_id, document);
                }
            }
        }

        let config = Config::parse(&self.project.load_config()?)
            .map_err(|error| anyhow::anyhow!("Configuration failed:\n{}", annotate([error])))?;

        let mut diagnostics = session.diagnostics();
        for refs in session.asset_references().values() {
            diagnostics.extend(
                (refs.iter())
                    .filter(|asset_ref| !self.project.root().resolve(asset_ref.path()).is_file())
                    .map(AssetReference::not_found),
            );
        }
        if (diagnostics.iter()).any(|d| d.severity() == DiagnosticSeverity::Error) {
            anyhow::bail!("Compilation failed:\n{}", annotate(diagnostics));
        }

        let asset_paths: BTreeSet<RootRelativeFilePath> = (session.asset_references().values())
            .flatten()
            .map(|asset_ref| asset_ref.path().clone())
            .collect();
        let hashed_filenames = compute_hashed_filenames(&asset_paths, &self.project)?;
        state.asset_files = (hashed_filenames.iter())
            .map(|(path, name)| (name.clone(), self.project.root().resolve(path)))
            .collect();
        state.asset_urls = Arc::new(
            (hashed_filenames.into_iter())
                .map(|(path, name)| (path, format!("/assets/{name}")))
                .collect(),
        );

        match config.css_input_path() {
            Some(css_input) => {
                let css = (state.session)
                    .compile_css_document(css_input, asset_path_rewriter(&state.asset_urls))
                    .ok_or_else(|| {
                        let path = self.project.root().resolve(css_input);
                        anyhow::anyhow!("CSS document {path:?} not found")
                    })?;
                let input = (css, state.session.sources());
                if state.tailwind_input.as_ref() != Some(&input) {
                    state.css = TailwindRunner::new().compile_once(&input.0, &input.1)?;
                    state.tailwind_input = Some(input);
                }
            }
            None => {
                state.css = String::new();
                state.tailwind_input = None;
            }
        }
        Ok(())
    }

    fn events(
        &self,
        page: &str,
        seed: u32,
        sent: &mut Sent,
    ) -> Vec<(DevServerEvent, Option<String>)> {
        let state = self
            .state
            .lock()
            .expect("no thread panics holding the state");
        let mut events = Vec::new();
        if sent.css.as_ref() != Some(&state.css) {
            sent.css = Some(state.css.clone());
            let text = state.css.clone();
            events.push((DevServerEvent::CssChanged { text }, None));
        }
        let module = match &state.error {
            Some(error) => Err(error.clone()),
            None => (state.session)
                .compile_page_js(page, Some(asset_path_rewriter(&state.asset_urls)))
                .and_then(|js| Ok((js, state.session.random_page_args_json(page, seed)?)))
                .map_err(|error| error.to_string()),
        };
        match module {
            Err(text) => {
                if sent.error != Some(Some(text.clone())) {
                    sent.error = Some(Some(text.clone()));
                    events.push((DevServerEvent::ShowError { text }, None));
                }
            }
            Ok((js, args)) => {
                if sent.error != Some(None) {
                    sent.error = Some(None);
                    events.push((DevServerEvent::ClearError, None));
                }
                let mut hasher = DefaultHasher::new();
                (&js, &args).hash(&mut hasher);
                let id = format!("{:016x}", hasher.finish());
                if sent.module.as_ref() != Some(&id) {
                    sent.module = Some(id.clone());
                    let args = RawValue::from_string(args).expect("the args are JSON");
                    events.push((DevServerEvent::ModuleChanged { js, args }, Some(id)));
                }
            }
        }
        events
    }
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

#[derive(Default)]
struct Sent {
    css: Option<String>,
    error: Option<Option<String>>,
    module: Option<String>,
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum DevServerEvent {
    ModuleChanged { js: String, args: Box<RawValue> },
    CssChanged { text: String },
    ShowError { text: String },
    ClearError,
}

async fn index(AxumState(dev): AxumState<Arc<Dev>>) -> Html<String> {
    let state = dev
        .state
        .lock()
        .expect("no thread panics holding the state");
    let links: String = (state.session.page_names().iter())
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

async fn shell(Path(page): Path<String>, Query(query): Query<PageQuery>) -> Html<String> {
    let query = EventsQuery {
        page,
        seed: query.seed,
    };
    let query = serde_urlencoded::to_string(&query).expect("a query serializes");
    let event_source_url =
        serde_json::to_string(&format!("/events?{query}")).expect("a string serializes");
    let (before_event_source_url, rest) = (SHELL_HTML.split_once("{{event_source_url}}"))
        .expect("the shell has a slot for the event source URL");
    let (before_shell_js, rest) =
        (rest.split_once("{{shell_js}}")).expect("the shell has a slot for shell.js");
    Html(format!(
        "{before_event_source_url}{event_source_url}{before_shell_js}{SHELL_JS}{rest}"
    ))
}

#[derive(Serialize, Deserialize)]
struct EventsQuery {
    page: String,
    seed: Option<u32>,
}

async fn events(
    AxumState(dev): AxumState<Arc<Dev>>,
    Query(query): Query<EventsQuery>,
    headers: HeaderMap,
) -> impl IntoResponse {
    let module = (headers.get("last-event-id"))
        .and_then(|id| id.to_str().ok())
        .map(str::to_string);
    let (sender, receiver) = mpsc::channel::<Result<Event, Infallible>>(16);
    tokio::spawn(async move {
        let mut generation = dev.generation.subscribe();
        let mut sent = Sent {
            module,
            ..Sent::default()
        };
        let retry = Event::default().retry(Duration::from_millis(250));
        let _ = sender.send(Ok(retry)).await;
        loop {
            generation.mark_unchanged();
            let events = dev.events(&query.page, query.seed.unwrap_or(0), &mut sent);
            for (event, id) in events {
                let mut event = Event::default()
                    .json_data(&event)
                    .expect("an event serializes");
                if let Some(id) = id {
                    event = event.id(id);
                }
                if sender.send(Ok(event)).await.is_err() {
                    return;
                }
            }
            tokio::select! {
                _ = generation.changed() => {}
                () = sender.closed() => return,
            }
        }
    });
    Sse::new(ReceiverStream::new(receiver)).keep_alive(KeepAlive::default())
}

async fn asset(AxumState(dev): AxumState<Arc<Dev>>, Path(file): Path<String>) -> Response {
    let path = {
        let state = dev
            .state
            .lock()
            .expect("no thread panics holding the state");
        state.asset_files.get(&file).cloned()
    };
    let Some(path) = path else {
        return (StatusCode::NOT_FOUND, "no such asset").into_response();
    };
    match tokio::fs::read(&path).await {
        Ok(bytes) => {
            let content_type = mime_guess::from_path(&path).first_or_octet_stream();
            ([(header::CONTENT_TYPE, content_type.to_string())], bytes).into_response()
        }
        Err(error) => (StatusCode::NOT_FOUND, error.to_string()).into_response(),
    }
}
