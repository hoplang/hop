use std::collections::{HashMap, HashSet};

use crate::document::CheapString;
use crate::ir::flat_html_element::FlatHtmlElement;
use crate::ir::flat_program::{FlatOp, FlatProgram};
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::value_id::ValueId;

use super::for_each_block;

#[derive(Default)]
pub struct Templates {
    parts: HashMap<ValueId, FlatOp>,
    roots: Vec<(ValueId, FlatHtmlElement)>,
    indices: HashMap<ValueId, usize>,
    strings: HashMap<ValueId, CheapString>,
    bools: HashMap<ValueId, bool>,
}

impl Templates {
    pub fn roots(&self) -> &[(ValueId, FlatHtmlElement)] {
        &self.roots
    }

    pub fn index(&self, root: ValueId) -> usize {
        self.indices[&root]
    }

    pub fn part(&self, var: ValueId) -> Option<&FlatOp> {
        self.parts.get(&var)
    }

    pub fn string_literal(&self, var: ValueId) -> Option<&CheapString> {
        self.strings.get(&var)
    }

    pub fn bool_literal(&self, var: ValueId) -> Option<bool> {
        self.bools.get(&var).copied()
    }
}

pub fn analyze(program: &FlatProgram) -> Templates {
    let mut templates = Templates::default();
    for_each_block(program, &mut |block| {
        let mut consumers = HashMap::new();
        let mut elements = HashSet::new();
        for binding in &block.bindings {
            let var = binding.binder.var;
            match &binding.op {
                FlatOp::HtmlElement(element) => {
                    if let Some(children) = element.children {
                        consumers.insert(children, var);
                    }
                    elements.insert(var);
                }
                FlatOp::HtmlConcat(parts) => {
                    for part in parts {
                        consumers.insert(*part, var);
                    }
                }
                FlatOp::Data(IrDataOp::StringLiteral(text)) => {
                    templates.strings.insert(var, text.clone());
                }
                FlatOp::Data(IrDataOp::BoolLiteral(value)) => {
                    templates.bools.insert(var, *value);
                }
                _ => {}
            }
        }
        for binding in &block.bindings {
            if let FlatOp::HtmlText(_)
            | FlatOp::HtmlSlot(_)
            | FlatOp::HtmlSeparator
            | FlatOp::Island(..)
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_) = &binding.op
            {
                let mut consumer = consumers.get(&binding.binder.var);
                while let Some(var) = consumer {
                    if elements.contains(var) {
                        templates
                            .parts
                            .insert(binding.binder.var, binding.op.clone());
                        break;
                    }
                    consumer = consumers.get(var);
                }
            }
        }
        for binding in &block.bindings {
            if let FlatOp::HtmlElement(element) = &binding.op
                && !templates.parts.contains_key(&binding.binder.var)
            {
                let var = binding.binder.var;
                templates.indices.insert(var, templates.roots.len());
                templates.roots.push((var, element.clone()));
            }
        }
    });
    templates
}
