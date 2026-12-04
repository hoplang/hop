use std::collections::HashSet;
use std::time::Duration;

use chromium_runner::{Chromium, ORIGIN};

use super::node_tree::{Node, node_tree};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_to_js::{PROBES_MODULE, RUNTIME_MODULES, emit};
use crate::ir::runtime::page_runtime::PageRuntime;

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
        for (name, source) in RUNTIME_MODULES.into_iter().chain([PROBES_MODULE]) {
            chromium.serve_module(&format!("/{name}"), source);
        }
        (chromium.evaluate(include_str!("harness.js")))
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
        (self.chromium).serve_module("/program.js", &emit(program, &[("body", entrypoint)]));
        let mounted = (self.chromium.evaluate(&format!(
            "Promise.all([import(\"{ORIGIN}/runtime.js\"), import(\"{ORIGIN}/program.js?{}\")])
              .then(([runtime, program]) => harness.mount(runtime, program.body))",
            self.mounts
        )))
        .map(drop)
        .map_err(|error| format!("the JS failed: {error}"));
        // Necessary to avoid accumulation of memory usage.
        self.chromium.collect_garbage();
        mounted
    }

    pub fn load(&mut self, program: &FlatProgram, entrypoint: EntrypointId) -> Result<(), String> {
        self.mounts += 1;
        self.labels.clear();
        (self.chromium).serve_module("/program.js", &emit(program, &[("body", entrypoint)]));
        let loaded = (self.chromium.evaluate(&format!(
            "Promise.all([import(\"{ORIGIN}/runtime.js\"), import(\"{ORIGIN}/program.js?{}\")])
              .then(([runtime, program]) => harness.load(runtime, program.body))",
            self.mounts
        )))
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
        (self.chromium.evaluate(&format!("harness.click({index})")))
            .map(drop)
            .map_err(|error| format!("the JS failed: {error}"))
    }

    pub fn check(&mut self, runtime: &PageRuntime<'_>) -> Result<(), String> {
        let labels: Vec<usize> = (runtime.shown().iter()).map(|shown| shown.label).collect();
        let shown = (self.chromium).evaluate(&format!(
            "harness.serializeDom({})",
            serde_json::json!(labels)
        ))?;
        let (got, before): (Vec<Node>, Vec<Option<usize>>) =
            serde_json::from_str(&shown).expect("the harness gives what the page shows");
        let expected = node_tree(runtime.html());
        if expected != got {
            return Err(format!(
                "the runtime and the page disagree\n runtime: {expected:?}\n    page: {got:?}"
            ));
        }
        let expected: Vec<Option<usize>> = (labels.iter())
            .map(|label| self.labels.contains(label).then_some(*label))
            .collect();
        if expected != before {
            return Err(format!(
                "the runtime and the page keep other elements, each by the label it had \
                 before, or none for a new one\n runtime: {expected:?}\n    page: {before:?}"
            ));
        }
        self.labels.extend(labels);
        Ok(())
    }
}
