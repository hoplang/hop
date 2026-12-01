use std::collections::HashSet;
use std::time::Duration;

use chromium_runner::Chromium;

use super::node_tree::{Node, node_tree};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_to_js::{RUNTIME_SCRIPT, emit};
use crate::ir::runtime::page_runtime::PageRuntime;

const LIMIT: Duration = Duration::from_millis(250);

pub struct Worker {
    chromium: Chromium,
    labels: HashSet<usize>,
}

impl Worker {
    pub fn start() -> Worker {
        let mut chromium = Chromium::start(LIMIT);
        (chromium.evaluate(include_str!("harness.js")))
            .unwrap_or_else(|error| panic!("harness.js failed: {error}"));
        (chromium.evaluate(RUNTIME_SCRIPT))
            .unwrap_or_else(|error| panic!("runtime.js failed: {error}"));
        Worker {
            chromium,
            labels: HashSet::new(),
        }
    }

    pub fn mount(&mut self, program: &FlatProgram, entrypoint: EntrypointId) -> Result<(), String> {
        self.labels.clear();
        let program = format!("{}\nreturn body;\n", emit(program, &[("body", entrypoint)]));
        let mounted = (self.chromium.evaluate(&format!(
            "harness.mount($.mount, new Function({})())",
            serde_json::json!(program)
        )))
        .map(drop)
        .map_err(|error| format!("the JS failed: {error}"));
        // Necessary to avoid accumulation of memory usage.
        self.chromium.collect_garbage();
        mounted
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
        (self.chromium).evaluate("harness.checkScopes()").map(drop)
    }
}
