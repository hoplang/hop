use std::collections::HashSet;

use crate::ir::flat_program::{FlatOp, FlatProgram};
use crate::ir::value_id::ValueId;

use super::for_each_block;
use super::reactivity::{Computation, Reactivity};
use super::templates::Templates;
use super::uses::{Reader, Uses};

#[derive(Default)]
pub struct Folds {
    folded: HashSet<ValueId>,
}

impl Folds {
    pub fn is_folded(&self, var: ValueId) -> bool {
        self.folded.contains(&var)
    }
}

pub fn analyze(
    program: &FlatProgram,
    reactivity: &Reactivity,
    uses: &Uses,
    templates: &Templates,
) -> Folds {
    let mut folds = Folds::default();
    for_each_block(program, &mut |block| {
        for binding in &block.bindings {
            let sink = binding.binder.var;
            let mut fold = |value: ValueId| {
                if reactivity.computation(value) == Some(Computation::Memo)
                    && uses.readers(value) == [Reader::Binding(sink)]
                    && uses.same_block(value, sink)
                {
                    folds.folded.insert(value);
                }
            };
            match &binding.op {
                FlatOp::HtmlElement(element) => element.for_each_attribute_operand(&mut fold),
                FlatOp::HtmlEscape(string) if templates.part(sink).is_some() => fold(*string),
                _ => {}
            }
        }
    });
    folds
}
