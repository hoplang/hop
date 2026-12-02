use crate::display::join;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::FlatOp;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::value_id::ValueId;

use super::analysis::Analysis;
use super::emit::{js_string, read, tracked};
use super::printer::Printer;

enum Shape {
    Element(String, Vec<(String, String)>),
    Text(String),
    Comment,
}

struct Node {
    shape: Shape,
    parent: Option<usize>,
    children: Vec<usize>,
    name: String,
    typ: &'static str,
    kind: &'static str,
    named: bool,
}

enum Part {
    Node(ValueId),
    Hole(ValueId),
}

struct Builder<'a> {
    analysis: &'a Analysis,
    root: ValueId,
    nodes: Vec<Node>,
    fills: Vec<String>,
}

pub fn shape(analysis: &Analysis, root: ValueId, element: &FlatHtmlElement) -> String {
    Builder::new(analysis, root, element).shape(0)
}

pub fn write(out: &mut Printer, analysis: &Analysis, root: ValueId, element: &FlatHtmlElement) {
    let builder = Builder::new(analysis, root, element);
    out.line(format!(
        "const {root} /*: DomElement */ = t{}();",
        analysis.templates.indices[&root]
    ));
    let mut walked = vec![false; builder.nodes.len()];
    walked[0] = true;
    for index in 0..builder.nodes.len() {
        if builder.nodes[index].named {
            builder.walk(out, index, &mut walked);
        }
    }
    for fill in &builder.fills {
        out.line(fill);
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
        let (typ, kind) = match shape {
            Shape::Element(..) => ("DomElement", "Element"),
            Shape::Text(_) => ("DomText", "Text"),
            Shape::Comment => ("DomComment", "Comment"),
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
            typ,
            kind,
            named: false,
        });
        if let Some(parent) = parent {
            self.nodes[parent].children.push(index);
        }
        index
    }

    fn name(&mut self, index: usize) -> String {
        self.nodes[index].named = true;
        self.nodes[index].name.clone()
    }

    fn element(&mut self, var: ValueId, element: &FlatHtmlElement, parent: Option<usize>) {
        let tag = element.element.as_str().to_string();
        let index = self.node(Shape::Element(tag, Vec::new()), parent, Some(var));
        let mut attributes = Vec::new();
        for (name, attribute) in &element.attributes {
            let quoted = js_string(name.as_str());
            let name = name.as_str().to_string();
            match attribute {
                FlatAttribute::Constant(value) => {
                    let value = value.as_ref().map_or("", |value| value.as_str());
                    attributes.push((name, value.to_string()));
                }
                FlatAttribute::Value(value) => match self.analysis.templates.literals.get(value) {
                    Some(IrDataOp::StringLiteral(text)) => {
                        attributes.push((name, text.as_str().to_string()));
                    }
                    _ if self.analysis.reactivity.accessors.contains(value) => {
                        let node = self.name(index);
                        (self.fills).push(format!("$.attrValue({node}, {quoted}, {value});"));
                    }
                    _ => {
                        let node = self.name(index);
                        (self.fills).push(format!("{node}.setAttribute({quoted}, {value});"));
                    }
                },
                FlatAttribute::Presence(value) => match self.analysis.templates.literals.get(value)
                {
                    Some(IrDataOp::BoolLiteral(present)) => {
                        if *present {
                            attributes.push((name, String::new()));
                        }
                    }
                    _ if self.analysis.reactivity.accessors.contains(value) => {
                        let node = self.name(index);
                        (self.fills).push(format!("$.attrPresence({node}, {quoted}, {value});"));
                    }
                    _ => {
                        let node = self.name(index);
                        (self.fills).push(format!("{node}.toggleAttribute({quoted}, {value});"));
                    }
                },
            }
        }
        if let Shape::Element(_, slot) = &mut self.nodes[index].shape {
            *slot = attributes;
        }
        if let Some(handler) = element.on_click {
            let node = self.name(index);
            let handler = tracked(self.analysis, handler);
            self.fills.push(format!("$.click({node}, {handler});"));
        }
        let Some(children) = element.children else {
            return;
        };
        let mut parts = Vec::new();
        let mut pending = vec![children];
        while let Some(var) = pending.pop() {
            match self.analysis.templates.parts.get(&var) {
                Some(FlatOp::HtmlConcat(concatenated)) => pending.extend(concatenated.iter().rev()),
                Some(_) => parts.push(Part::Node(var)),
                None => parts.push(Part::Hole(var)),
            }
        }
        if let [Part::Node(only)] = parts.as_slice()
            && let FlatOp::HtmlEscape(string) = &self.analysis.templates.parts[only]
            && !matches!(
                self.analysis.templates.literals.get(string),
                Some(IrDataOp::StringLiteral(_))
            )
        {
            let node = self.name(index);
            self.fills
                .push(match self.analysis.reactivity.accessors.contains(string) {
                    true => format!("$.content({node}, {string});"),
                    false => format!("{node}.textContent = {};", read(self.analysis, *string)),
                });
            return;
        }
        if let [Part::Hole(html)] = parts.as_slice() {
            let node = self.name(index);
            self.fills.push(format!("$.fill({node}, {html});"));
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
                    (self.fills).push(format!("$.insert({node}, {start}, {end}, {html});"));
                }
            }
        }
    }

    fn html(&mut self, var: ValueId, parent: usize) {
        match &self.analysis.templates.parts[&var] {
            FlatOp::HtmlText(text) => {
                self.node(
                    Shape::Text(text.as_str().to_string()),
                    Some(parent),
                    Some(var),
                );
            }
            FlatOp::HtmlEscape(string) => match self.analysis.templates.literals.get(string) {
                Some(IrDataOp::StringLiteral(text)) => {
                    let text = text.as_str().to_string();
                    self.node(Shape::Text(text), Some(parent), Some(var));
                }
                _ => {
                    let index = self.node(Shape::Text(String::new()), Some(parent), Some(var));
                    let node = self.name(index);
                    match self.analysis.reactivity.accessors.contains(string) {
                        true => self.fills.push(format!("$.bindText({node}, {string});")),
                        false => {
                            let value = read(self.analysis, *string);
                            self.fills.push(format!("{node}.data = {value};"));
                        }
                    }
                }
            },
            FlatOp::HtmlElement(element) => self.element(var, element, Some(parent)),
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
        let position = (siblings.iter())
            .position(|sibling| *sibling == index)
            .expect("a node is a child of its parent");
        let (from, step) = match position {
            0 => (parent, "child"),
            _ => (siblings[position - 1], "next"),
        };
        self.walk(out, from, walked);
        let node = &self.nodes[index];
        out.line(format!(
            "const {} /*: {} */ = $.{step}({}, $.{});",
            node.name, node.typ, self.nodes[from].name, node.kind
        ));
        walked[index] = true;
    }

    fn shape(&self, index: usize) -> String {
        let node = &self.nodes[index];
        match &node.shape {
            Shape::Element(tag, attributes) => {
                let attributes = (attributes.iter())
                    .flat_map(|(name, value)| [js_string(name), js_string(value)]);
                let children = node.children.iter().map(|child| self.shape(*child));
                format!(
                    "[{}, [{}], [{}]]",
                    js_string(tag),
                    join(attributes, ", "),
                    join(children, ", ")
                )
            }
            Shape::Text(text) => js_string(text),
            Shape::Comment => "null".to_string(),
        }
    }
}
