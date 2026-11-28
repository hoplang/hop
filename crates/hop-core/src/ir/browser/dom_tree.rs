use std::collections::BTreeMap;

use serde::Deserialize;

use crate::ir::runtime::value::{Html, HtmlNode};

#[derive(Debug, PartialEq, Deserialize)]
#[serde(untagged)]
pub enum DomNode {
    Text(String),
    Element {
        tag: String,
        attributes: BTreeMap<String, String>,
        children: Vec<DomNode>,
    },
}

pub fn dom_tree(html: &Html<'_>) -> Vec<DomNode> {
    let mut out = Vec::new();
    push_html(html, &mut out);
    out
}

fn push_html(html: &Html<'_>, out: &mut Vec<DomNode>) {
    match html.node() {
        HtmlNode::Text(text) => push_text(text, out),
        HtmlNode::Escape(string) => push_text(string, out),
        HtmlNode::Concat(parts) => {
            for part in parts {
                push_html(part, out);
            }
        }
        HtmlNode::Element {
            element,
            attributes,
            children,
            ..
        } => {
            let attributes = (attributes.iter())
                .map(|attribute| {
                    let value = attribute.value.as_deref().unwrap_or("");
                    (attribute.name.as_str().to_string(), value.to_string())
                })
                .collect();
            let mut inner = Vec::new();
            if !element.is_void() {
                push_html(children, &mut inner);
            }
            out.push(DomNode::Element {
                tag: element.as_str().to_string(),
                attributes,
                children: inner,
            });
        }
    }
}

fn push_text(text: &str, out: &mut Vec<DomNode>) {
    if text.is_empty() {
        return;
    }
    if let Some(DomNode::Text(last)) = out.last_mut() {
        last.push_str(text);
    } else {
        out.push(DomNode::Text(text.to_string()));
    }
}
