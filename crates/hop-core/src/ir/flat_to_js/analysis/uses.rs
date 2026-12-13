use std::collections::HashMap;

use crate::ir::flat_program::FlatProgram;
use crate::ir::value_id::ValueId;

use super::for_each_block;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Reader {
    Binding(ValueId),
    Result,
}

#[derive(Default)]
pub struct Uses {
    readers: HashMap<ValueId, Vec<Reader>>,
    blocks: HashMap<ValueId, usize>,
}

impl Uses {
    pub fn readers(&self, var: ValueId) -> &[Reader] {
        self.readers.get(&var).map_or(&[], Vec::as_slice)
    }

    pub fn same_block(&self, left: ValueId, right: ValueId) -> bool {
        self.blocks[&left] == self.blocks[&right]
    }
}

pub fn analyze(program: &FlatProgram) -> Uses {
    let mut uses = Uses::default();
    let mut count = 0;
    for_each_block(program, &mut |block| {
        for binding in &block.bindings {
            uses.blocks.insert(binding.binder.var, count);
            binding.op.for_each_operand(&mut |operand| {
                uses.readers
                    .entry(operand)
                    .or_default()
                    .push(Reader::Binding(binding.binder.var));
            });
        }
        uses.readers
            .entry(block.result)
            .or_default()
            .push(Reader::Result);
        count += 1;
    });
    uses
}
