use std::collections::HashSet;
use std::time::Duration;

use chromium_runner::{Chromium, ORIGIN};

use super::node_tree::{Node, node_tree};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_to_js::{RUNTIME_MODULES, emit};
use crate::ir::runtime::page_runtime::PageRuntime;
use crate::ir::runtime::state::{IterationKey, Step};
use crate::ir::value_id::ValueId;

const LIMIT: Duration = Duration::from_millis(250);

const MOUNTS_PER_BROWSER: usize = 256;

pub struct Worker {
    chromium: Chromium,
    labels: HashSet<usize>,
    mounts: usize,
}

impl Worker {
    pub fn start() -> Worker {
        let mut chromium = Chromium::start(LIMIT);
        let probes = ("probes.js", include_str!("probes.js"));
        for (name, source) in RUNTIME_MODULES.into_iter().chain([probes]) {
            chromium.serve_module(&format!("/{name}"), source);
        }
        chromium
            .evaluate(include_str!("harness.js"))
            .unwrap_or_else(|error| panic!("harness.js failed: {error}"));
        Worker {
            chromium,
            labels: HashSet::new(),
            mounts: 0,
        }
    }

    pub fn mount(&mut self, program: &FlatProgram, entrypoint: EntrypointId) -> Result<(), String> {
        if self.mounts >= MOUNTS_PER_BROWSER {
            *self = Worker::start();
        }
        self.mounts += 1;
        self.labels.clear();
        self.chromium
            .serve_module("/program.js", &emit(program, &[("body", entrypoint)]));
        let mounted = self
            .chromium
            .evaluate(&format!(
                "Promise.all([import(\"{ORIGIN}/runtime.js\"), import(\"{ORIGIN}/program.js?{}\")])
              .then(([runtime, program]) => harness.mount(runtime, program.body))",
                self.mounts
            ))
            .map(drop)
            .map_err(|error| format!("the JS failed: {error}"));
        // Necessary to avoid accumulation of memory usage.
        self.chromium.collect_garbage();
        mounted
    }

    pub fn load(
        &mut self,
        program: &FlatProgram,
        entrypoint: EntrypointId,
        hot_reload: bool,
    ) -> Result<(), String> {
        self.mounts += 1;
        self.labels.clear();
        self.chromium
            .serve_module("/program.js", &emit(program, &[("body", entrypoint)]));
        let loaded = self
            .chromium
            .evaluate(&format!(
                "Promise.all([
                import(\"{ORIGIN}/runtime.js\"),
                import(\"{ORIGIN}/program.js?{}\"),
                import(\"{ORIGIN}/hot_reload.js\"),
              ])
              .then(([runtime, program, {{ HotReload }}]) =>
                harness.load(runtime, program.body, {hot_reload} ? new HotReload() : null))",
                self.mounts
            ))
            .map(drop)
            .map_err(|error| format!("the JS failed: {error}"));
        self.chromium.collect_garbage();
        loaded
    }

    pub fn element_is_disabled(&mut self, index: usize) -> bool {
        match self
            .chromium
            .evaluate(&format!("harness.elementIsDisabled({index})"))
        {
            Ok(disabled) => disabled == "true",
            Err(error) => panic!("harness.js failed: {error}"),
        }
    }

    pub fn click(&mut self, index: usize) -> Result<(), String> {
        self.chromium
            .evaluate(&format!("harness.click({index})"))
            .map(drop)
            .map_err(|error| format!("the JS failed: {error}"))
    }

    pub fn type_into(&mut self, index: usize, text: &str) -> Result<(), String> {
        let text = serde_json::to_string(text).expect("a string serializes");
        let script = format!("harness.typeInto({index}, {text})");
        self.chromium
            .evaluate(&script)
            .map(drop)
            .map_err(|error| format!("the JS failed: {error}"))
    }

    pub fn check(&mut self, runtime: &PageRuntime<'_>) -> Result<(), String> {
        let labels: Vec<usize> = runtime.shown().iter().map(|shown| shown.label).collect();
        let text_inputs: Vec<bool> = runtime
            .shown()
            .iter()
            .map(|shown| shown.text_input)
            .collect();
        let checkboxes: Vec<bool> = runtime.shown().iter().map(|shown| shown.checkbox).collect();
        let shown = self.chromium.evaluate(&format!(
            "harness.serializeDom({}, {}, {})",
            serde_json::json!(labels),
            serde_json::json!(text_inputs),
            serde_json::json!(checkboxes)
        ))?;
        let (got, before): (Vec<Node>, Vec<Option<usize>>) =
            serde_json::from_str(&shown).expect("the harness gives what the page shows");
        let expected = node_tree(runtime.html(), runtime.state());
        if expected != got {
            return Err(format!(
                "the runtime and the page disagree\n runtime: {expected:?}\n    page: {got:?}"
            ));
        }
        let expected: Vec<Option<usize>> = labels
            .iter()
            .map(|label| self.labels.contains(label).then_some(*label))
            .collect();
        if expected != before {
            return Err(format!(
                "the runtime and the page keep other elements, each by the label it had \
                 before, or none for a new one\n runtime: {expected:?}\n    page: {before:?}"
            ));
        }
        self.labels.extend(labels);
        let mut expected: Vec<String> = runtime
            .cell_paths()
            .iter()
            .map(|(path, cell)| site_json(path, *cell).to_string())
            .collect();
        expected.sort();
        let got = self.chromium.evaluate("harness.cellPaths()")?;
        let got: Vec<serde_json::Value> =
            serde_json::from_str(&got).expect("the harness gives the paths of the cells");
        let mut got: Vec<String> = got.iter().map(serde_json::Value::to_string).collect();
        got.sort();
        if expected != got {
            return Err(format!(
                "the runtime and the page disagree on the cells\n runtime: {expected:?}\n    page: {got:?}"
            ));
        }
        let mut expected: Vec<String> = runtime
            .interval_paths()
            .iter()
            .map(|(_, path, var, period)| {
                let serde_json::Value::Array(mut entry) = site_json(path, *var) else {
                    unreachable!("a site is a path and a binding");
                };
                entry.push(serde_json::json!(period.max(&0)));
                serde_json::Value::Array(entry).to_string()
            })
            .collect();
        expected.sort();
        let (intervals, live) = self.intervals()?;
        let mut got: Vec<String> = intervals.iter().map(serde_json::Value::to_string).collect();
        got.sort();
        if expected != got || live != intervals.len() {
            return Err(format!(
                "the runtime and the page disagree on the intervals\n runtime: {expected:?}\n    \
                 page: {got:?}, with {live} live timers"
            ));
        }
        Ok(())
    }

    pub fn tick(&mut self, path: &[Step], var: ValueId) -> Result<(), String> {
        let site = site_json(path, var);
        let (intervals, _) = self.intervals()?;
        let index = intervals
            .iter()
            .position(|interval| {
                interval
                    .as_array()
                    .is_some_and(|entry| entry[..2] == site.as_array().unwrap()[..])
            })
            .ok_or_else(|| format!("the page declares no interval at {site}"))?;
        self.chromium
            .evaluate(&format!("harness.tick({index})"))
            .map(drop)
            .map_err(|error| format!("the JS failed: {error}"))
    }

    fn intervals(&mut self) -> Result<(Vec<serde_json::Value>, usize), String> {
        let got = self.chromium.evaluate("harness.intervals()")?;
        Ok(serde_json::from_str(&got).expect("the harness gives the intervals and live timers"))
    }
}

fn site_json(path: &[Step], var: ValueId) -> serde_json::Value {
    let path: Vec<serde_json::Value> = path
        .iter()
        .map(|step| match step {
            Step::Call(var) => serde_json::json!({"kind": 0, "site": var.index()}),
            Step::Arm(var, arm) => {
                serde_json::json!({"kind": 1, "site": var.index(), "arm": arm})
            }
            Step::Iteration(var, key, occurrence) => {
                let key = match key {
                    IterationKey::Int(key) => serde_json::json!(key),
                    IterationKey::String(key) => serde_json::json!(&**key),
                };
                serde_json::json!({
                    "kind": 2,
                    "site": var.index(),
                    "key": key,
                    "occurrence": occurrence
                })
            }
            Step::Apply(var, lambda) => serde_json::json!({
                "kind": 3,
                "site": var.index(),
                "lambda": lambda.index()
            }),
        })
        .collect();
    serde_json::json!([path, var.index()])
}
