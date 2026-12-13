use std::collections::BTreeMap;

use serde::Deserialize;

use crate::ir::runtime::page_runtime::{InputMode, input_mode};
use crate::ir::runtime::state::State;
use crate::ir::runtime::value::{Html, HtmlNode};

#[derive(Debug, PartialEq, Deserialize)]
#[serde(untagged)]
pub enum Node {
    Text(String),
    Element {
        tag: String,
        svg: bool,
        attributes: BTreeMap<String, String>,
        value: Option<String>,
        checked: Option<bool>,
        children: Vec<Node>,
    },
}

pub fn node_tree(html: &Html<'_>, state: &State<'_>) -> Vec<Node> {
    let mut out = Vec::new();
    push_html(html, state, &mut out);
    out
}

fn push_html(html: &Html<'_>, state: &State<'_>, out: &mut Vec<Node>) {
    match html.node() {
        HtmlNode::Text(text) => push_text(text, out),
        HtmlNode::Escape(string) => push_text(string, out),
        HtmlNode::Concat(parts) => {
            for part in parts {
                push_html(part, state, out);
            }
        }
        HtmlNode::Element {
            element,
            attributes,
            children,
            value,
            identity,
            ..
        } => {
            let mode = input_mode(element, attributes);
            let pushed = match mode {
                Some(InputMode::Checkbox | InputMode::Attribute) => value.as_deref(),
                Some(InputMode::Text | InputMode::Unmodelled) | None => None,
            };
            let attributes = attributes
                .iter()
                .map(|attribute| {
                    let value = attribute.value.as_deref().unwrap_or("");
                    let name = element.dom_attribute_name(attribute.name.as_str());
                    (name, value.to_string())
                })
                .chain(pushed.map(|value| ("value".to_string(), value.to_string())))
                .collect();
            let mut inner = Vec::new();
            if !element.is_void() {
                push_html(children, state, &mut inner);
            }
            out.push(Node::Element {
                tag: element.as_str().to_string(),
                svg: element.is_svg(),
                attributes,
                value: match mode {
                    Some(InputMode::Text) => state.text(*identity).map(str::to_string),
                    Some(InputMode::Checkbox | InputMode::Attribute | InputMode::Unmodelled)
                    | None => None,
                },
                checked: match mode {
                    Some(InputMode::Checkbox) => state.checked(*identity),
                    Some(InputMode::Text | InputMode::Attribute | InputMode::Unmodelled) | None => {
                        None
                    }
                },
                children: inner,
            });
        }
    }
}

fn push_text(text: &str, out: &mut Vec<Node>) {
    if text.is_empty() {
        return;
    }
    if let Some(Node::Text(last)) = out.last_mut() {
        last.push_str(text);
    } else {
        out.push(Node::Text(text.to_string()));
    }
}
