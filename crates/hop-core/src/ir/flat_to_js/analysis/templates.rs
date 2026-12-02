use std::collections::{HashMap, HashSet};

use crate::ir::flat_html_element::FlatHtmlElement;
use crate::ir::flat_program::{FlatOp, FlatProgram};
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::value_id::ValueId;

use super::for_each_block;

#[derive(Default)]
pub struct Templates {
    pub parts: HashMap<ValueId, FlatOp>,
    pub roots: Vec<(ValueId, FlatHtmlElement)>,
    pub indices: HashMap<ValueId, usize>,
    pub literals: HashMap<ValueId, IrDataOp>,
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
                FlatOp::Data(op @ (IrDataOp::StringLiteral(_) | IrDataOp::BoolLiteral(_))) => {
                    templates.literals.insert(var, op.clone());
                }
                _ => {}
            }
        }
        for binding in &block.bindings {
            if let FlatOp::HtmlText(_)
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_) = &binding.op
            {
                let mut consumer = consumers.get(&binding.binder.var);
                while let Some(var) = consumer {
                    if elements.contains(var) {
                        (templates.parts).insert(binding.binder.var, binding.op.clone());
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
