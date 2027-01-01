use std::fmt::{self, Write as _};
use std::time::Duration;

use serde::Deserialize;

use crate::ir::flat_to_js::js_string;
use crate::ir::runtime::value::Value;
use crate::symbols::field_name::FieldName;

pub(super) const LIMIT: Duration = Duration::from_millis(250);

#[derive(Deserialize)]
pub(super) struct Observation {
    failure: Option<Failure>,
    pub(super) tree: Vec<Node>,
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
pub(super) enum Node {
    Text { text: String },
    Element(Element),
}

#[derive(Deserialize, Debug)]
pub(super) struct Element {
    tag: String,
    svg: bool,
    label: usize,
    attributes: Vec<(String, String)>,
    value: Option<String>,
    checked: Option<bool>,
    clickable: bool,
    pressable: bool,
    focusable: bool,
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
    pub pressable: bool,
    pub focusable: bool,
    pub typeable: bool,
}

pub(super) fn compare(
    name: &str,
    observed: &Observation,
    reference: &Observation,
) -> Result<Option<Snapshot>, String> {
    let failures = [&observed.failure, &reference.failure];
    if failures
        .iter()
        .any(|failure| failure.as_ref().is_some_and(|failure| failure.exhausted))
    {
        return Ok(None);
    }
    if failures.iter().any(|failure| failure.is_some()) {
        let [observed, reference] = failures.map(|failure| {
            failure
                .as_ref()
                .map_or("no failure", |failure| failure.message.as_str())
        });
        return Err(format!(
            "the pages failed\n{name:>12}: {observed}\n   reference: {reference}"
        ));
    }
    if observed.tree != reference.tree {
        return Err(different_dom(name, observed, reference));
    }
    let [mut observed_timers, mut reference_timers] =
        [observed.timers.clone(), reference.timers.clone()];
    observed_timers.sort();
    reference_timers.sort();
    if observed_timers != reference_timers {
        return Err(format!(
            "the pages run different timers, each as (period, next due)\n{name:>12}: {observed_timers:?}\n   reference: {reference_timers:?}"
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
                pressable: element.pressable,
                focusable: element.focusable,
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

pub(super) fn different_dom(name: &str, observed: &Observation, reference: &Observation) -> String {
    let (shown, expected) = (observed.to_string(), reference.to_string());
    match shown == expected {
        true => format!(
            "the pages show different DOM\n{name:>12}: {:#?}\n   reference: {:#?}",
            observed.tree, reference.tree
        ),
        false => format!(
            "the pages show different DOM\n-- {name} --\n{shown}-- reference --\n{expected}"
        ),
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
            && self.pressable == other.pressable
            && self.focusable == other.focusable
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

pub(super) fn write_js_value(value: &Value<'_>, out: &mut String) {
    let fields = |out: &mut String, fields: &[(FieldName, Value<'_>)]| {
        for (name, value) in fields {
            write!(out, "{}: ", js_string(name.as_str())).unwrap();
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
        Value::Int(int) => write!(out, "({int})").unwrap(),
        Value::Float(float) if float.is_nan() => out.push_str("NaN"),
        Value::Float(float) if float.is_infinite() && *float > 0.0 => out.push_str("Infinity"),
        Value::Float(float) if float.is_infinite() => out.push_str("(-Infinity)"),
        Value::Float(float) => write!(out, "({float:?})").unwrap(),
        Value::Array(array) => elements(out, &mut array.iter()),
        Value::Tuple(tuple) => elements(out, &mut tuple.iter()),
        Value::Record(record) => {
            out.push('{');
            fields(out, record);
            out.push('}');
        }
        Value::Enum(variant, variant_fields) => {
            write!(out, "{{_tag: {}, ", js_string(variant.as_str())).unwrap();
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
