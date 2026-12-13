use std::collections::HashMap;
use std::fmt;
use std::rc::Rc;

use crate::html::{HtmlElementKind, write_escaped_html};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::FlatProgram;
use crate::ir::runtime::clicks::clicks;
use crate::ir::runtime::eval_error::EvalError;
use crate::ir::runtime::flat_evaluator::{
    invoke_entrypoint, run_handlers, run_input_handler, run_interval_handler,
};
use crate::ir::runtime::state::{ElementId, Interval, IntervalId, State};
use crate::ir::runtime::value::{Closure, Html, HtmlAttribute, HtmlNode, Value};
use crate::symbols::attribute_name::AttributeName;

/// An entrypoint as a page runs it: the state of its cells and elements, the
/// Html its latest render gave, and the label of each element it has shown.
///
/// A click applies its handlers in a mutation transaction on the state, then
/// renders the entrypoint in a render transaction on the state the handlers
/// leave, and the runtime takes the state and the Html the render gives. The
/// runtime takes nothing until both have finished, so a click that fails,
/// whether a handler or the render after it, leaves the runtime as it was.
///
/// An element is labelled by the order in which a render first shows it, in
/// document order, so that its label does not depend on the identity the
/// evaluator gives it. The runtime is displayed as the latest render, with
/// each element written with its label.
pub struct PageRuntime<'a> {
    program: &'a FlatProgram,
    entrypoint: EntrypointId,
    args: HashMap<AttributeName, Value<'a>>,
    state: State<'a>,
    html: Html<'a>,
    targets: Vec<(ElementId, Vec<Rc<Closure<'a>>>)>,
    shown: Vec<Shown>,
    element_labels: Labels<ElementId>,
    input_handlers: HashMap<ElementId, Rc<Closure<'a>>>,
    intervals: Vec<Interval<'a>>,
    interval_labels: Labels<IntervalId>,
}

/// An element the latest render shows.
pub struct Shown {
    pub label: usize,
    pub tag: String,
    /// Whether the element has a handler or is inside an element that has
    /// one.
    pub clickable: bool,
    pub text_input: bool,
    pub checkbox: bool,
}

pub enum InputMode {
    Text,
    Checkbox,
    Attribute,
    Unmodelled,
}

pub fn input_mode(element: &HtmlElementKind, attributes: &[HtmlAttribute]) -> Option<InputMode> {
    if !matches!(element, HtmlElementKind::Input) {
        return None;
    }
    let typ = attributes
        .iter()
        .find(|attribute| attribute.name.as_str().eq_ignore_ascii_case("type"))
        .and_then(|attribute| attribute.value.as_deref())
        .unwrap_or("")
        .to_ascii_lowercase();
    Some(match typ.as_str() {
        "checkbox" => InputMode::Checkbox,
        "hidden" | "submit" | "image" | "reset" | "button" | "radio" => InputMode::Attribute,
        "email" | "url" | "number" | "range" | "date" | "month" | "week" | "time"
        | "datetime-local" | "color" | "file" => InputMode::Unmodelled,
        _ => InputMode::Text,
    })
}

impl<'a> PageRuntime<'a> {
    /// Render the entrypoint on the arguments, from a state with no cells
    /// and no elements.
    pub fn open(
        program: &'a FlatProgram,
        entrypoint: EntrypointId,
        args: HashMap<AttributeName, Value<'a>>,
    ) -> Result<Self, EvalError> {
        let render = State::default().begin_render();
        let (value, state, intervals) =
            invoke_entrypoint(program, entrypoint, args.clone(), render)?;
        let mut runtime = PageRuntime {
            program,
            entrypoint,
            args,
            state,
            html: value.unwrap_html(),
            targets: Vec::new(),
            shown: Vec::new(),
            element_labels: Labels::default(),
            input_handlers: HashMap::new(),
            intervals,
            interval_labels: Labels::default(),
        };
        runtime.show();
        Ok(runtime)
    }

    /// The elements the latest render shows, in document order.
    pub fn shown(&self) -> &[Shown] {
        &self.shown
    }

    pub fn html(&self) -> &Html<'a> {
        &self.html
    }

    pub fn state(&self) -> &State<'a> {
        &self.state
    }

    pub fn reload(&mut self) {
        self.state.rebuild_fields();
    }

    #[cfg(test)]
    pub fn cell_paths(
        &self,
    ) -> Vec<(
        Vec<crate::ir::runtime::state::Step>,
        crate::ir::value_id::ValueId,
    )> {
        self.state.cell_paths()
    }

    /// The markup of the latest render, as written to a page.
    pub fn markup(&self) -> String {
        let mut markup = String::new();
        self.html.write(&mut markup);
        markup
    }

    /// Click the element with the label. A click on an element that is
    /// neither clickable nor a checkbox does nothing. Panics if the latest
    /// render does not show the element.
    pub fn click(&mut self, label: usize) -> Result<(), EvalError> {
        let Some(shown) = self.shown.iter().find(|shown| shown.label == label) else {
            panic!("e{label} is not shown");
        };
        let identity = self.element_labels.identity(label);
        let before = shown
            .checkbox
            .then(|| self.state.checked(identity).expect("an input is a field"));
        let handlers = self
            .targets
            .iter()
            .find(|(target, _)| *target == identity)
            .map(|(_, handlers)| handlers);
        if handlers.is_none() && before.is_none() {
            return Ok(());
        }
        let mut mutations = self.state.begin_mutations();
        if let Some(before) = before {
            mutations.check(identity, !before);
        }
        let prevented = match handlers {
            Some(handlers) => run_handlers(handlers, &mut mutations, self.program)?,
            None => false,
        };
        let render = mutations.commit().begin_render();
        let (value, mut state, mut intervals) =
            invoke_entrypoint(self.program, self.entrypoint, self.args.clone(), render)?;
        let mut html = value.unwrap_html();
        if let Some(before) = before {
            let input = match shown_element(&html, identity) {
                Some(HtmlNode::Element {
                    value,
                    on_input: Some(handler),
                    ..
                }) => Some((value.clone(), handler.clone())),
                _ => None,
            };
            match (prevented, state.checked(identity), input) {
                (true, Some(_), _) => {
                    let mut restore = state.begin_mutations();
                    restore.check(identity, before);
                    state = restore.commit();
                }
                (false, Some(checked), Some((value, handler))) => {
                    let text = value.unwrap_or_else(|| "on".into());
                    let mut mutations = state.begin_mutations();
                    run_input_handler(&handler, &text, checked, &mut mutations, self.program)?;
                    let render = mutations.commit().begin_render();
                    let (value, next, declared) = invoke_entrypoint(
                        self.program,
                        self.entrypoint,
                        self.args.clone(),
                        render,
                    )?;
                    state = next;
                    html = value.unwrap_html();
                    intervals = declared;
                }
                _ => {}
            }
        }
        self.state = state;
        self.html = html;
        self.intervals = intervals;
        self.show();
        Ok(())
    }

    pub fn type_into(&mut self, label: usize, text: &str) -> Result<(), EvalError> {
        let Some(shown) = self.shown.iter().find(|shown| shown.label == label) else {
            panic!("e{label} is not shown");
        };
        if !shown.text_input {
            panic!("e{label} is not a text field");
        }
        let identity = self.element_labels.identity(label);
        let text: Rc<str> = text.replace(['\n', '\r'], "").into();
        let checked = self.state.checked(identity).expect("an input is a field");
        let mut mutations = self.state.begin_mutations();
        mutations.type_text(identity, text.clone());
        let Some(handler) = self.input_handlers.get(&identity) else {
            self.state = mutations.commit();
            return Ok(());
        };
        run_input_handler(handler, &text, checked, &mut mutations, self.program)?;
        let render = mutations.commit().begin_render();
        let (value, state, intervals) =
            invoke_entrypoint(self.program, self.entrypoint, self.args.clone(), render)?;
        self.state = state;
        self.html = value.unwrap_html();
        self.intervals = intervals;
        self.show();
        Ok(())
    }

    pub fn intervals(&self) -> Vec<(usize, i32)> {
        self.intervals
            .iter()
            .map(|interval| (self.interval_labels.get(interval.identity), interval.period))
            .collect()
    }

    #[cfg(test)]
    pub fn interval_paths(
        &self,
    ) -> Vec<(
        usize,
        Vec<crate::ir::runtime::state::Step>,
        crate::ir::value_id::ValueId,
        i32,
    )> {
        self.intervals
            .iter()
            .map(|interval| {
                let (path, var) = self.state.interval_path(interval.identity);
                let label = self.interval_labels.get(interval.identity);
                (label, path, var, interval.period)
            })
            .collect()
    }

    pub fn tick(&mut self, label: usize) -> Result<(), EvalError> {
        let identity = self.interval_labels.identity(label);
        let Some(interval) = self
            .intervals
            .iter()
            .find(|interval| interval.identity == identity)
        else {
            panic!("i{label} is not declared");
        };
        let mut mutations = self.state.begin_mutations();
        run_interval_handler(&interval.handler, &mut mutations, self.program)?;
        let render = mutations.commit().begin_render();
        let (value, state, intervals) =
            invoke_entrypoint(self.program, self.entrypoint, self.args.clone(), render)?;
        self.state = state;
        self.html = value.unwrap_html();
        self.intervals = intervals;
        self.show();
        Ok(())
    }

    /// Take the clicks of the latest render, and the elements it shows,
    /// labelling those that no render has shown before in document order.
    fn show(&mut self) {
        for interval in &self.intervals {
            self.interval_labels.label(interval.identity);
        }
        self.targets = clicks(&self.html);
        self.shown.clear();
        self.input_handlers.clear();
        let mut pending = vec![&self.html];
        while let Some(html) = pending.pop() {
            match html.node() {
                HtmlNode::Element {
                    element,
                    attributes,
                    children,
                    on_input,
                    identity,
                    ..
                } => {
                    self.shown.push(Shown {
                        label: self.element_labels.label(*identity),
                        tag: element.as_str().to_string(),
                        clickable: self.targets.iter().any(|(target, _)| target == identity),
                        text_input: matches!(
                            input_mode(element, attributes),
                            Some(InputMode::Text)
                        ),
                        checkbox: matches!(
                            input_mode(element, attributes),
                            Some(InputMode::Checkbox)
                        ),
                    });
                    if let Some(handler) = on_input {
                        self.input_handlers.insert(*identity, handler.clone());
                    }
                    pending.push(children);
                }
                HtmlNode::Concat(parts) => pending.extend(parts.iter().rev()),
                HtmlNode::Text(_) | HtmlNode::Escape(_) => {}
            }
        }
    }
}

fn shown_element<'h, 'a>(html: &'h Html<'a>, identity: ElementId) -> Option<&'h HtmlNode<'a>> {
    let mut pending = vec![html];
    while let Some(html) = pending.pop() {
        match html.node() {
            node @ HtmlNode::Element {
                children,
                identity: found,
                ..
            } => {
                if *found == identity {
                    return Some(node);
                }
                pending.push(children);
            }
            HtmlNode::Concat(parts) => pending.extend(parts.iter()),
            HtmlNode::Text(_) | HtmlNode::Escape(_) => {}
        }
    }
    None
}

/// The labels of the elements a run shows, by the order in which it first
/// shows them.
struct Labels<T> {
    identities: Vec<T>,
    labels: HashMap<T, usize>,
}

impl<T> Default for Labels<T> {
    fn default() -> Self {
        Labels {
            identities: Vec::new(),
            labels: HashMap::new(),
        }
    }
}

impl<T: Copy + Eq + std::hash::Hash> Labels<T> {
    /// The label of the identity, which takes the next label if the run has not
    /// shown it before. Should be called on each element a render shows, in
    /// document order.
    fn label(&mut self, node: T) -> usize {
        *self.labels.entry(node).or_insert_with(|| {
            self.identities.push(node);
            self.identities.len()
        })
    }

    /// The label of the identity. Panics if the run has not shown it.
    fn get(&self, node: T) -> usize {
        self.labels[&node]
    }

    /// The identity of the label. Panics if the run has not shown it.
    fn identity(&self, label: usize) -> T {
        self.identities[label - 1]
    }
}

impl fmt::Display for PageRuntime<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let mut out = String::new();
        let mut items = Vec::new();
        collect_items(&self.html, &mut items);
        write_items(&items, 0, &self.element_labels, &self.state, &mut out);
        f.write_str(&out)
    }
}

enum Item<'h, 'a> {
    Element(&'h Html<'a>),
    Text(String),
}

/// The elements and the text of the Html, with each run of text that is
/// not split by an element joined, and escaped as written to a page.
fn collect_items<'h, 'a>(html: &'h Html<'a>, out: &mut Vec<Item<'h, 'a>>) {
    let push_text = |out: &mut Vec<Item<'h, 'a>>, text: &str| match out.last_mut() {
        Some(Item::Text(last)) => last.push_str(text),
        _ => out.push(Item::Text(text.to_string())),
    };
    match html.node() {
        HtmlNode::Text(text) => {
            let mut escaped = String::new();
            write_escaped_html(text, &mut escaped);
            push_text(out, &escaped);
        }
        HtmlNode::Escape(text) => {
            let mut escaped = String::new();
            write_escaped_html(text, &mut escaped);
            push_text(out, &escaped);
        }
        HtmlNode::Element { .. } => out.push(Item::Element(html)),
        HtmlNode::Concat(parts) => {
            for part in parts {
                collect_items(part, out);
            }
        }
    }
}

/// Write each item on lines of its own at the depth, with text trimmed and
/// text that is only whitespace left out.
fn write_items(
    items: &[Item<'_, '_>],
    depth: usize,
    labels: &Labels<ElementId>,
    state: &State<'_>,
    out: &mut String,
) {
    for item in items {
        match item {
            Item::Text(text) => {
                let text = text.trim();
                if !text.is_empty() {
                    out.push_str(&"  ".repeat(depth));
                    out.push_str(text);
                    out.push('\n');
                }
            }
            Item::Element(html) => write_element(html, depth, labels, state, out),
        }
    }
}

/// Write the element with its label, on one line if its children are a
/// single text and indented below it otherwise.
fn write_element(
    html: &Html<'_>,
    depth: usize,
    labels: &Labels<ElementId>,
    state: &State<'_>,
    out: &mut String,
) {
    let HtmlNode::Element {
        element,
        attributes,
        children,
        value,
        checked,
        identity,
        ..
    } = html.node()
    else {
        unreachable!("an item is an element or text");
    };
    out.push_str(&"  ".repeat(depth));
    out.push_str(&format!("<{}@e{}", element.as_str(), labels.get(*identity)));
    for attribute in attributes {
        out.push(' ');
        out.push_str(attribute.name.as_str());
        if let Some(value) = &attribute.value {
            out.push_str("=\"");
            write_escaped_html(value, out);
            out.push('"');
        }
    }
    match input_mode(element, attributes) {
        Some(InputMode::Text) => {
            let text = state.text(*identity).expect("an input is a field");
            if value.is_some() || !text.is_empty() {
                out.push_str(" {value: \"");
                write_escaped_html(text, out);
                out.push_str("\"}");
            }
        }
        Some(mode @ (InputMode::Checkbox | InputMode::Attribute)) => {
            if let Some(value) = value {
                out.push_str(" value=\"");
                write_escaped_html(value, out);
                out.push('"');
            }
            if matches!(mode, InputMode::Checkbox) {
                let now = state.checked(*identity).expect("an input is a field");
                if checked.is_some() || now {
                    out.push_str(&format!(" {{checked: {now}}}"));
                }
            }
        }
        Some(InputMode::Unmodelled) | None => {}
    }
    out.push('>');
    if element.is_void() {
        out.push('\n');
        return;
    }
    let mut items = Vec::new();
    collect_items(children, &mut items);
    if let [Item::Text(text)] = items.as_slice() {
        out.push_str(text);
    } else if !items.is_empty() {
        out.push('\n');
        write_items(&items, depth + 1, labels, state, out);
        out.push_str(&"  ".repeat(depth));
    }
    out.push_str(&format!("</{}>\n", element.as_str()));
}
