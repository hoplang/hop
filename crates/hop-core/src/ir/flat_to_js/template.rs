use crate::display::join;
use crate::html::HtmlElementKind;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::FlatOp;
use crate::ir::value_id::ValueId;

use super::analysis::Analysis;
use super::emit::{js_string, read};
use super::printer::Printer;
use super::types;

enum Shape {
    Element(HtmlElementKind, Vec<(String, String)>),
    Text(String),
    Comment,
}

struct Node {
    shape: Shape,
    parent: Option<usize>,
    children: Vec<usize>,
    name: String,
    kind: &'static str,
    named: bool,
}

enum Fill {
    Line(String),
    Effect { sources: String, callback: String },
}

enum Part {
    Node(ValueId),
    Hole(ValueId),
}

struct Builder<'a> {
    analysis: &'a Analysis,
    root: ValueId,
    nodes: Vec<Node>,
    fills: Vec<Fill>,
}

pub fn shape(analysis: &Analysis, root: ValueId, element: &FlatHtmlElement) -> String {
    Builder::new(analysis, root, element).shape(0)
}

pub fn write(
    out: &mut Printer,
    analysis: &Analysis,
    scope: &str,
    root: ValueId,
    element: &FlatHtmlElement,
) {
    let builder = Builder::new(analysis, root, element);
    out.line(format!(
        "const {root} /*: DomElement */ = t{}();",
        analysis.templates.index(root)
    ));
    let mut walked = vec![false; builder.nodes.len()];
    walked[0] = true;
    for index in 0..builder.nodes.len() {
        if builder.nodes[index].named {
            builder.walk(out, index, &mut walked);
        }
    }
    for fill in &builder.fills {
        let fill = match fill {
            Fill::Line(line) => line.clone(),
            Fill::Effect { sources, callback } => {
                format!("$.effect({scope}, [{sources}], {callback});")
            }
        };
        for line in fill.lines() {
            out.line(line);
        }
    }
}

impl<'a> Builder<'a> {
    fn new(analysis: &'a Analysis, root: ValueId, element: &FlatHtmlElement) -> Builder<'a> {
        let mut builder = Builder {
            analysis,
            root,
            nodes: Vec::new(),
            fills: Vec::new(),
        };
        builder.element(root, element, None);
        builder
    }

    fn node(&mut self, shape: Shape, parent: Option<usize>, var: Option<ValueId>) -> usize {
        let index = self.nodes.len();
        let kind = match shape {
            Shape::Element(..) => "Element",
            Shape::Text(_) => "Text",
            Shape::Comment => "Comment",
        };
        let name = match var {
            Some(var) => var.to_string(),
            None => format!("{}n{index}", self.root),
        };
        self.nodes.push(Node {
            shape,
            parent,
            children: Vec::new(),
            name,
            kind,
            named: false,
        });
        if let Some(parent) = parent {
            self.nodes[parent].children.push(index);
        }
        index
    }

    fn sink(&mut self, value: ValueId, write: impl Fn(&str) -> String) {
        let analysis = self.analysis;
        if !analysis.folds.is_folded(value) {
            let write = write(&format!("$.read({value})"));
            self.fills.push(Fill::Effect {
                sources: value.to_string(),
                callback: format!("() => {{ {write}; }}"),
            });
            return;
        }
        let sources = join(analysis.reactivity.sources(value), ", ").to_string();
        let typ = types::data(analysis.types.data_type(value));
        let write = write("next");
        self.fills.push(Fill::Effect {
            sources,
            callback: format!(
                "(last /*: {typ} | void */) => {{\n  const next = {value}();\n  if (next !== last) {write};\n  return next;\n}}"
            ),
        });
    }

    fn name(&mut self, index: usize) -> String {
        self.nodes[index].named = true;
        self.nodes[index].name.clone()
    }

    fn element(&mut self, var: ValueId, element: &FlatHtmlElement, parent: Option<usize>) {
        let analysis = self.analysis;
        let kind = element.element.clone();
        let index = self.node(Shape::Element(kind, Vec::new()), parent, Some(var));
        let mut attributes = Vec::new();
        for (name, attribute) in &element.attributes {
            let name = element.element.dom_attribute_name(name.as_str());
            let quoted = js_string(&name);
            match attribute {
                FlatAttribute::Constant(value) => {
                    let value = value.as_ref().map_or("", |value| value.as_str());
                    attributes.push((name, value.to_string()));
                }
                FlatAttribute::Value(value) => match analysis.templates.string_literal(*value) {
                    Some(text) => {
                        attributes.push((name, text.as_str().to_string()));
                    }
                    None if analysis.reactivity.is_tracked(*value) => {
                        let node = self.name(index);
                        self.sink(*value, |data| {
                            format!("{node}.setAttribute({quoted}, {data})")
                        });
                    }
                    _ => {
                        let node = self.name(index);
                        self.fills.push(Fill::Line(format!(
                            "{node}.setAttribute({quoted}, {value});"
                        )));
                    }
                },
                FlatAttribute::Presence(value) => match analysis.templates.bool_literal(*value) {
                    Some(present) => {
                        if present {
                            attributes.push((name, String::new()));
                        }
                    }
                    None if analysis.reactivity.is_tracked(*value) => {
                        let node = self.name(index);
                        self.sink(*value, |present| {
                            format!("{node}.toggleAttribute({quoted}, {present})")
                        });
                    }
                    _ => {
                        let node = self.name(index);
                        self.fills.push(Fill::Line(format!(
                            "{node}.toggleAttribute({quoted}, {value});"
                        )));
                    }
                },
            }
        }
        if let Shape::Element(_, slot) = &mut self.nodes[index].shape {
            *slot = attributes;
        }
        if let Some(value) = element.value {
            let node = self.name(index);
            match analysis.reactivity.is_tracked(value) {
                true => self.sink(value, |data| format!("$.setValue({node}, {data})")),
                false => {
                    let data = read(analysis, value);
                    self.fills
                        .push(Fill::Line(format!("$.setValue({node}, {data});")));
                }
            }
        }
        if let Some(checked) = element.checked {
            let node = self.name(index);
            match analysis.reactivity.is_tracked(checked) {
                true => self.sink(checked, |data| format!("{node}.checked = {data}")),
                false => {
                    let data = read(analysis, checked);
                    self.fills
                        .push(Fill::Line(format!("{node}.checked = {data};")));
                }
            }
        }
        if let Some(handler) = element.on_click {
            let node = self.name(index);
            self.fills
                .push(Fill::Line(format!("$.onClick({node}, {handler});")));
        }
        if let Some(handler) = element.on_input {
            let node = self.name(index);
            self.fills
                .push(Fill::Line(format!("$.onInput({node}, {handler});")));
        }
        let Some(children) = element.children else {
            return;
        };
        let mut parts = Vec::new();
        let mut pending = vec![children];
        while let Some(var) = pending.pop() {
            match analysis.templates.part(var) {
                Some(FlatOp::HtmlConcat(concatenated)) => pending.extend(concatenated.iter().rev()),
                Some(_) => parts.push(Part::Node(var)),
                None => parts.push(Part::Hole(var)),
            }
        }
        if let [Part::Node(only)] = parts.as_slice()
            && let Some(FlatOp::HtmlEscape(string)) = analysis.templates.part(*only)
            && analysis.templates.string_literal(*string).is_none()
        {
            let node = self.name(index);
            match analysis.reactivity.is_tracked(*string) {
                true => self.sink(*string, |data| format!("$.setText({node}, {data})")),
                false => {
                    let data = read(analysis, *string);
                    self.fills
                        .push(Fill::Line(format!("{node}.textContent = {data};")));
                }
            }
            return;
        }
        if let [Part::Hole(html)] = parts.as_slice() {
            let node = self.name(index);
            self.fills
                .push(Fill::Line(format!("$.fill({node}, {html});")));
            return;
        }
        for part in parts {
            match part {
                Part::Node(var) => self.html(var, index),
                Part::Hole(html) => {
                    let start = self.node(Shape::Comment, Some(index), None);
                    let end = self.node(Shape::Comment, Some(index), None);
                    let node = self.name(index);
                    let (start, end) = (self.name(start), self.name(end));
                    self.fills.push(Fill::Line(format!(
                        "$.insert({node}, {start}, {end}, {html});"
                    )));
                }
            }
        }
    }

    fn html(&mut self, var: ValueId, parent: usize) {
        let analysis = self.analysis;
        match analysis.templates.part(var) {
            Some(FlatOp::HtmlText(text)) => {
                self.node(
                    Shape::Text(text.as_str().to_string()),
                    Some(parent),
                    Some(var),
                );
            }
            Some(FlatOp::HtmlEscape(string)) => match analysis.templates.string_literal(*string) {
                Some(text) => {
                    let text = text.as_str().to_string();
                    self.node(Shape::Text(text), Some(parent), Some(var));
                }
                None => {
                    let index = self.node(Shape::Text(String::new()), Some(parent), Some(var));
                    let node = self.name(index);
                    match analysis.reactivity.is_tracked(*string) {
                        true => self.sink(*string, |data| format!("{node}.data = {data}")),
                        false => {
                            let value = read(self.analysis, *string);
                            self.fills
                                .push(Fill::Line(format!("{node}.data = {value};")));
                        }
                    }
                }
            },
            Some(FlatOp::HtmlElement(element)) => self.element(var, element, Some(parent)),
            _ => unreachable!("a template holds texts and elements"),
        }
    }

    fn walk(&self, out: &mut Printer, index: usize, walked: &mut [bool]) {
        if walked[index] {
            return;
        }
        let parent = self.nodes[index]
            .parent
            .expect("only the root has no parent");
        let siblings = &self.nodes[parent].children;
        let position = siblings
            .iter()
            .position(|sibling| *sibling == index)
            .expect("a node is a child of its parent");
        let (from, step) = match position {
            0 => (parent, "firstChild"),
            _ => (siblings[position - 1], "nextSibling"),
        };
        self.walk(out, from, walked);
        let node = &self.nodes[index];
        out.line(format!(
            "const {} = {}.{step};",
            node.name, self.nodes[from].name
        ));
        out.line(format!(
            "ASSERT({} instanceof {}, \"a clone has the shape of its template\");",
            node.name, node.kind
        ));
        walked[index] = true;
    }

    fn shape(&self, index: usize) -> String {
        let node = &self.nodes[index];
        match &node.shape {
            Shape::Element(kind, attributes) => {
                let attributes = attributes
                    .iter()
                    .flat_map(|(name, value)| [js_string(name), js_string(value)]);
                let children = node.children.iter().map(|child| self.shape(*child));
                format!(
                    "[{}, [{}], [{}]{}]",
                    js_string(kind.as_str()),
                    join(attributes, ", "),
                    join(children, ", "),
                    if kind.is_svg() { ", true" } else { "" }
                )
            }
            Shape::Text(text) => js_string(text),
            Shape::Comment => "null".to_string(),
        }
    }
}
