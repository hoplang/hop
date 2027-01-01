use std::fmt::Write as _;

use chromium_runner::Chromium;
use serde::Deserialize;

use super::observation::{LIMIT, Observation, Snapshot, compare, different_dom, write_js_value};
use crate::ir::flat_to_js::{PROBES_MODULE, RUNTIME_MODULES, js_string};
use crate::ir::frontend_reference::REFERENCE_MODULE;
use crate::ir::runtime::value::Value;
use crate::symbols::attribute_name::AttributeName;

const LOADS_PER_BROWSER: usize = 256;

pub struct IslandBrowser {
    chromium: Chromium,
    loads: usize,
}

#[derive(Debug, Clone, Default)]
pub struct Keydown {
    pub key: &'static str,
    pub code: &'static str,
    pub shift_key: bool,
    pub ctrl_key: bool,
    pub alt_key: bool,
    pub meta_key: bool,
    pub repeat: bool,
    pub is_composing: bool,
}

#[derive(Debug, Clone, Copy)]
pub enum Focus {
    In,
    Out,
}

#[derive(Deserialize)]
struct Loaded {
    server: Observation,
    live: Observation,
    reference: Observation,
    replaced: Option<String>,
}

#[derive(Deserialize)]
struct Observed {
    live: Observation,
    reference: Observation,
}

impl IslandBrowser {
    pub fn start() -> IslandBrowser {
        let mut chromium = Chromium::start(LIMIT);
        let page = ("page.js", include_str!("page.js"));
        let probes = ("probes.js", include_str!("probes.js"));
        for (name, source) in RUNTIME_MODULES
            .into_iter()
            .chain([probes, REFERENCE_MODULE, page])
        {
            chromium.serve(&format!("/{name}"), source);
        }
        chromium.serve("/hop/probes.js", PROBES_MODULE.1);
        chromium
            .evaluate::<()>(include_str!("island.js"))
            .unwrap_or_else(|error| panic!("the driver failed: {error}"));
        IslandBrowser { chromium, loads: 0 }
    }

    pub fn load(
        &mut self,
        html: &str,
        assets: &[(String, String)],
        reference_program: &str,
        args: &[(AttributeName, Value<'_>)],
    ) -> Result<Option<Snapshot>, String> {
        if self.loads >= LOADS_PER_BROWSER {
            *self = IslandBrowser::start();
        }
        for (path, source) in assets {
            self.chromium.serve(&format!("/{path}"), source);
        }
        self.loads += 1;
        self.chromium
            .serve("/reference_program.js", reference_program);
        let mut literal = String::from("{");
        for (name, value) in args {
            write!(literal, "{}: ", js_string(name.as_str())).unwrap();
            write_js_value(value, &mut literal);
            literal.push_str(", ");
        }
        literal.push('}');
        let expression = format!(
            "island.load({}, {}, {literal})",
            js_string(html),
            js_string(&format!("reference_program.js?{}", self.loads)),
        );
        let Some(loaded) = self.chromium.evaluate_in_time::<Loaded>(&expression) else {
            return Ok(None);
        };
        let loaded = loaded?;
        let snapshot = compare("live", &loaded.live, &loaded.reference)?;
        if snapshot.is_some() && loaded.server.tree != loaded.reference.tree {
            return Err(format!(
                "the server renders a document the client does not\n{}",
                different_dom("server", &loaded.server, &loaded.reference)
            ));
        }
        if let Some(replaced) = loaded.replaced.filter(|_| snapshot.is_some()) {
            return Err(format!(
                "the page replaced nodes the server wrote as it started: {replaced}"
            ));
        }
        Ok(snapshot)
    }

    pub fn click(&mut self, label: usize) -> Result<Option<Snapshot>, String> {
        self.run(&format!("island.click({label})"))
    }

    pub fn press(&mut self, label: usize, keydown: &Keydown) -> Result<Option<Snapshot>, String> {
        self.run(&format!(
            "island.press({label}, {{key: {}, code: {}, shiftKey: {}, ctrlKey: {}, altKey: {}, metaKey: {}, repeat: {}, isComposing: {}}})",
            js_string(keydown.key),
            js_string(keydown.code),
            keydown.shift_key,
            keydown.ctrl_key,
            keydown.alt_key,
            keydown.meta_key,
            keydown.repeat,
            keydown.is_composing,
        ))
    }

    pub fn focus(&mut self, label: usize, kind: Focus) -> Result<Option<Snapshot>, String> {
        let kind = match kind {
            Focus::In => "focusin",
            Focus::Out => "focusout",
        };
        self.run(&format!("island.focus({label}, {})", js_string(kind)))
    }

    pub fn take_focus(&mut self, label: usize) -> Result<Option<Snapshot>, String> {
        self.run(&format!("island.takeFocus({label})"))
    }

    pub fn type_into(&mut self, label: usize, units: &[u16]) -> Result<Option<Snapshot>, String> {
        let units: Vec<String> = units.iter().map(u16::to_string).collect();
        self.run(&format!(
            "island.typeInto({label}, String.fromCharCode({}))",
            units.join(", ")
        ))
    }

    pub fn advance(&mut self, ms: u64) -> Result<Option<Snapshot>, String> {
        self.run(&format!("island.advance({ms})"))
    }

    fn run(&mut self, expression: &str) -> Result<Option<Snapshot>, String> {
        let Some(observed) = self.chromium.evaluate_in_time::<Observed>(expression) else {
            return Ok(None);
        };
        let observed = observed?;
        compare("live", &observed.live, &observed.reference)
    }
}
