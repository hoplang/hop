use std::fmt;
use std::time::Duration;

use chromium_runner::{Chromium, ORIGIN};
use serde::Deserialize;

use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_to_js::{PROBES_MODULE, RUNTIME_MODULES, emit, js_string};
use crate::ir::frontend_reference::{REFERENCE_MODULE, emit_reference};
use crate::ir::runtime::value::Value;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::field_name::FieldName;

const LIMIT: Duration = Duration::from_millis(250);

const MOUNTS_PER_BROWSER: usize = 256;

pub struct Differential {
    chromium: Chromium,
    mounts: usize,
    loads: usize,
    spoiled: bool,
}

#[derive(Deserialize)]
struct Observed {
    incremental: Observation,
    reference: Observation,
    states: States,
}

#[derive(Deserialize)]
struct States {
    incremental: Vec<String>,
    reference: Vec<String>,
}

#[derive(Deserialize)]
struct Observation {
    failure: Option<Failure>,
    tree: Vec<Node>,
    timers: Vec<(i64, i64)>,
    next_due: Option<u64>,
}

#[derive(Deserialize)]
struct Failure {
    message: String,
    exhausted: bool,
}

#[derive(Deserialize, PartialEq, Debug)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum Node {
    Text { text: String },
    Element(Element),
}

#[derive(Deserialize, Debug)]
struct Element {
    tag: String,
    svg: bool,
    label: usize,
    attributes: Vec<(String, String)>,
    value: Option<String>,
    checked: Option<bool>,
    clickable: bool,
    typeable: bool,
    children: Vec<Node>,
}

pub struct Snapshot {
    pub description: String,
    pub targets: Vec<Target>,
    pub next_due: Option<u64>,
}

pub struct Target {
    pub label: usize,
    pub tag: String,
    pub clickable: bool,
    pub typeable: bool,
}

impl Differential {
    pub fn start() -> Differential {
        let mut chromium = Chromium::start(LIMIT);
        let page = ("page.js", include_str!("page.js"));
        let probes = ("probes.js", include_str!("probes.js"));
        for (name, source) in RUNTIME_MODULES
            .into_iter()
            .chain([probes, REFERENCE_MODULE, page])
        {
            chromium.serve_module(&format!("/{name}"), source);
        }
        chromium.serve_module("/hop/probes.js", PROBES_MODULE.1);
        for script in [include_str!("differential.js"), "differential.start()"] {
            chromium
                .evaluate(script)
                .unwrap_or_else(|error| panic!("the driver failed: {error}"));
        }
        Differential {
            chromium,
            mounts: 0,
            loads: 0,
            spoiled: false,
        }
    }

    pub fn mount(
        &mut self,
        program: &FlatProgram,
        entry: EntrypointId,
        args: &[(&AttributeName, &Value<'_>)],
    ) -> Result<Option<Snapshot>, String> {
        if self.mounts >= MOUNTS_PER_BROWSER {
            *self = Differential::start();
        } else if self.spoiled {
            self.chromium
                .evaluate("differential.start()")
                .unwrap_or_else(|error| panic!("the driver failed: {error}"));
            self.spoiled = false;
        }
        self.mounts += 1;
        self.prepare(program, entry)?;
        self.chromium.collect_garbage();
        let mut literal = String::from("{");
        for (name, value) in args {
            literal.push_str(&format!("{}: ", js_string(name.as_str())));
            write_js_value(value, &mut literal);
            literal.push_str(", ");
        }
        literal.push('}');
        self.run(&format!("differential.mount({literal})"))
    }

    pub fn reload(
        &mut self,
        program: &FlatProgram,
        entry: EntrypointId,
    ) -> Result<Option<Snapshot>, String> {
        self.prepare(program, entry)?;
        self.run("differential.reload()")
    }

    pub fn load_afresh(
        &mut self,
        program: &FlatProgram,
        entry: EntrypointId,
    ) -> Result<Option<Snapshot>, String> {
        self.prepare(program, entry)?;
        self.run("differential.loadAfresh()")
    }

    pub fn click(&mut self, label: usize) -> Result<Option<Snapshot>, String> {
        self.run(&format!("differential.click({label})"))
    }

    pub fn type_into(&mut self, label: usize, text: &str) -> Result<Option<Snapshot>, String> {
        let text = serde_json::to_string(text).expect("a string serializes");
        self.run(&format!("differential.typeInto({label}, {text})"))
    }

    pub fn advance(&mut self, ms: u64) -> Result<Option<Snapshot>, String> {
        self.run(&format!("differential.advance({ms})"))
    }

    fn run(&mut self, expression: &str) -> Result<Option<Snapshot>, String> {
        let outcome = match self.chromium.evaluate_in_time(expression) {
            None => Ok(None),
            Some(reply) => reply.and_then(|reply| {
                let observed: Observed = serde_json::from_str(&reply).expect("the driver replies");
                observed.compare()
            }),
        };
        self.spoiled |= !matches!(outcome, Ok(Some(_)));
        outcome
    }

    fn prepare(&mut self, program: &FlatProgram, entry: EntrypointId) -> Result<(), String> {
        self.loads += 1;
        self.chromium
            .serve_module("/program.js", &emit(program, &[("body", entry)]));
        self.chromium
            .serve_module("/reference_program.js", &emit_reference(program, entry));
        let origin = serde_json::to_string(ORIGIN).expect("a string serializes");
        self.chromium
            .evaluate(&format!("differential.prepare({origin}, {})", self.loads))
            .map(drop)
    }
}

impl Observed {
    fn compare(self) -> Result<Option<Snapshot>, String> {
        let Observed {
            incremental,
            reference,
            states,
        } = self;
        let failures = [&incremental.failure, &reference.failure];
        if failures
            .iter()
            .any(|failure| failure.as_ref().is_some_and(|failure| failure.exhausted))
        {
            return Ok(None);
        }
        if failures.iter().any(|failure| failure.is_some()) {
            let [incremental, reference] = failures.map(|failure| {
                failure
                    .as_ref()
                    .map_or("no failure", |failure| failure.message.as_str())
            });
            return Err(format!(
                "the pages failed\n incremental: {incremental}\n   reference: {reference}"
            ));
        }
        if incremental.tree != reference.tree {
            let (shown, expected) = (incremental.to_string(), reference.to_string());
            return Err(match shown == expected {
                true => format!(
                    "the pages show different DOM\n incremental: {:#?}\n   reference: {:#?}",
                    incremental.tree, reference.tree
                ),
                false => format!(
                    "the pages show different DOM\n-- incremental --\n{shown}-- reference --\n{expected}"
                ),
            });
        }
        let [mut incremental_timers, mut reference_timers] =
            [incremental.timers.clone(), reference.timers.clone()];
        incremental_timers.sort();
        reference_timers.sort();
        if incremental_timers != reference_timers {
            return Err(format!(
                "the pages run different timers, each as (period, next due)\n incremental: {incremental_timers:?}\n   reference: {reference_timers:?}"
            ));
        }
        if states.incremental != states.reference {
            let [incremental_only, reference_only] = [
                (&states.incremental, &states.reference),
                (&states.reference, &states.incremental),
            ]
            .map(|(ours, theirs)| {
                ours.iter()
                    .filter(|path| !theirs.contains(path))
                    .map(|path| format!("\n    {path}"))
                    .collect::<String>()
            });
            return Err(format!(
                "the pages keep states at different paths\n incremental only:{incremental_only}\n reference only:{reference_only}"
            ));
        }
        let mut targets = Vec::new();
        let mut pending: Vec<&Node> = reference.tree.iter().rev().collect();
        while let Some(node) = pending.pop() {
            if let Node::Element(element) = node {
                targets.push(Target {
                    label: element.label,
                    tag: element.tag.clone(),
                    clickable: element.clickable,
                    typeable: element.typeable,
                });
                pending.extend(element.children.iter().rev());
            }
        }
        Ok(Some(Snapshot {
            description: reference.to_string(),
            targets,
            next_due: reference.next_due,
        }))
    }
}

impl PartialEq for Element {
    fn eq(&self, other: &Element) -> bool {
        let [mut ours, mut theirs] =
            [self, other].map(|element| element.attributes.iter().collect::<Vec<_>>());
        ours.sort();
        theirs.sort();
        self.tag == other.tag
            && self.svg == other.svg
            && self.label == other.label
            && ours == theirs
            && self.value == other.value
            && self.checked == other.checked
            && self.clickable == other.clickable
            && self.typeable == other.typeable
            && self.children == other.children
    }
}

fn escape(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '"' => out.push_str("&quot;"),
            '\r' => out.push_str("&#13;"),
            c => out.push(c),
        }
    }
    out
}

fn describe(nodes: &[Node], depth: usize, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    let indent = "  ".repeat(depth);
    for node in nodes {
        let element = match node {
            Node::Text { text } => {
                let text = escape(text);
                if !text.trim().is_empty() {
                    writeln!(f, "{indent}{}", text.trim())?;
                }
                continue;
            }
            Node::Element(element) => element,
        };
        write!(f, "{indent}<{}@e{}", element.tag, element.label)?;
        for (name, value) in &element.attributes {
            write!(f, " {name}=\"{}\"", escape(value))?;
        }
        let attribute = |wanted: &str| {
            element
                .attributes
                .iter()
                .find(|(name, _)| name == wanted)
                .map(|(_, value)| value.as_str())
        };
        if let Some(value) = &element.value {
            let toggle = attribute("type").is_some_and(|kind| {
                kind.eq_ignore_ascii_case("checkbox") || kind.eq_ignore_ascii_case("radio")
            });
            if value != attribute("value").unwrap_or(if toggle { "on" } else { "" }) {
                write!(f, " {{value: {value:?}}}")?;
            }
        }
        if element.checked == Some(true) {
            write!(f, " {{checked: true}}")?;
        }
        let shown: Vec<&Node> = element
            .children
            .iter()
            .filter(|child| match child {
                Node::Text { text } => !escape(text).trim().is_empty(),
                Node::Element(_) => true,
            })
            .collect();
        match shown.as_slice() {
            [] => writeln!(f, "/>")?,
            [Node::Text { text }] => writeln!(f, ">{}</{}>", escape(text), element.tag)?,
            _ => {
                writeln!(f, ">")?;
                describe(&element.children, depth + 1, f)?;
                writeln!(f, "{indent}</{}>", element.tag)?;
            }
        }
    }
    Ok(())
}

fn write_js_value(value: &Value<'_>, out: &mut String) {
    let fields = |out: &mut String, fields: &[(FieldName, Value<'_>)]| {
        for (name, value) in fields {
            out.push_str(&format!("{}: ", js_string(name.as_str())));
            write_js_value(value, out);
            out.push_str(", ");
        }
    };
    let elements = |out: &mut String, elements: &mut dyn Iterator<Item = &Value<'_>>| {
        out.push('[');
        for element in elements {
            write_js_value(element, out);
            out.push_str(", ");
        }
        out.push(']');
    };
    match value {
        Value::String(string) => out.push_str(&js_string(string)),
        Value::Bool(bool) => out.push_str(&bool.to_string()),
        Value::Int(int) => out.push_str(&format!("({int})")),
        Value::Float(float) if float.is_nan() => out.push_str("NaN"),
        Value::Float(float) if float.is_infinite() && *float > 0.0 => out.push_str("Infinity"),
        Value::Float(float) if float.is_infinite() => out.push_str("(-Infinity)"),
        Value::Float(float) => out.push_str(&format!("({float:?})")),
        Value::Array(array) => elements(out, &mut array.iter()),
        Value::Tuple(tuple) => elements(out, &mut tuple.iter()),
        Value::Record(record) => {
            out.push('{');
            fields(out, record);
            out.push('}');
        }
        Value::Enum(variant, variant_fields) => {
            out.push_str(&format!("{{_tag: {}, ", js_string(variant.as_str())));
            fields(out, variant_fields);
            out.push('}');
        }
        Value::Option(None) => out.push_str("{_tag: \"None\"}"),
        Value::Option(Some(inner)) => {
            out.push_str("{_tag: \"Some\", value: ");
            write_js_value(inner, out);
            out.push('}');
        }
        Value::Html(_) | Value::Closure(_) => panic!("a page argument is data"),
    }
}

impl fmt::Display for Observation {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        describe(&self.tree, 0, f)?;
        for (ms, due) in &self.timers {
            writeln!(f, "interval every {ms}ms, next at {due}ms")?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::flat_program_generator::random_program_with_test_view;
    use arbitrary::Unstructured;

    const TYPED: &[&str] = &["", "A", "AB", "<b>", "a\"b'c", "line\nbreak\r"];

    const MAX_SEED_BYTES: u32 = 16_384;

    #[test]
    #[ignore = "needs chromium"]
    fn fuzz_incremental_js_follows_the_reference() {
        fn agreed(
            outcome: Result<Option<Snapshot>, String>,
            steps: &[String],
            context: &dyn Fn() -> String,
        ) -> Option<Snapshot> {
            outcome.unwrap_or_else(|error| panic!("after {steps:?}: {error}\n\n{}", context()))
        }
        let entry = EntrypointId::new(0);
        let mut differential = Differential::start();
        arbtest::arbtest(|u| {
            let choices: [u8; 10] = u.arbitrary()?;
            let other_bytes: [u8; 256] = u.arbitrary()?;
            let other = random_program_with_test_view(&mut Unstructured::new(&other_bytes));
            let flat = random_program_with_test_view(u);
            let context = || {
                format!(
                    "Flat:\n{flat}\nJS:\n{}\nReference JS:\n{}",
                    emit(&flat, &[("body", entry)]),
                    emit_reference(&flat, entry)
                )
            };
            let mut steps: Vec<String> = vec!["mount".to_string()];
            if agreed(differential.mount(&flat, entry, &[]), &steps, &context).is_none() {
                return Ok(());
            }
            steps.push("load again".to_string());
            if agreed(differential.load_afresh(&flat, entry), &steps, &context).is_none() {
                return Ok(());
            }
            steps.push("mount in a second root".to_string());
            let Some(mut snapshot) =
                agreed(differential.mount(&flat, entry, &[]), &steps, &context)
            else {
                return Ok(());
            };
            for (position, choice) in choices.into_iter().enumerate() {
                let typeable: Vec<&Target> = snapshot
                    .targets
                    .iter()
                    .filter(|target| target.typeable)
                    .collect();
                let clickable: Vec<&Target> = snapshot
                    .targets
                    .iter()
                    .filter(|target| target.clickable)
                    .collect();
                let outcome = if position == choices.len() / 2 {
                    steps.push("reload".to_string());
                    differential.reload(&flat, entry)
                } else if choice % 4 == 0 && !typeable.is_empty() {
                    let label = typeable[usize::from(choice / 4) % typeable.len()].label;
                    let text = TYPED[usize::from(choice / 16) % TYPED.len()];
                    steps.push(format!("type {text:?} into e{label}"));
                    differential.type_into(label, text)
                } else if choice % 4 == 1
                    && let Some(due) = snapshot.next_due
                {
                    steps.push(format!("advance {due}ms"));
                    differential.advance(due)
                } else if !clickable.is_empty() {
                    let label = clickable[usize::from(choice) % clickable.len()].label;
                    steps.push(format!("click e{label}"));
                    differential.click(label)
                } else {
                    break;
                };
                let Some(next) = agreed(outcome, &steps, &context) else {
                    return Ok(());
                };
                snapshot = next;
            }
            steps.push("reload".to_string());
            if agreed(differential.reload(&flat, entry), &steps, &context).is_none() {
                return Ok(());
            }
            steps.push("load again".to_string());
            if agreed(differential.load_afresh(&flat, entry), &steps, &context).is_none() {
                return Ok(());
            }
            steps.push("load another program".to_string());
            let with_other = || {
                format!(
                    "{}\nOther Flat:\n{other}\nOther JS:\n{}\nOther reference JS:\n{}",
                    context(),
                    emit(&other, &[("body", entry)]),
                    emit_reference(&other, entry)
                )
            };
            agreed(differential.load_afresh(&other, entry), &steps, &with_other);
            Ok(())
        })
        .size_max(MAX_SEED_BYTES);
    }
}
