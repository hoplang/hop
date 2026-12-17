use std::collections::HashMap;

use crate::hop::typing::Pattern;
use crate::ir::flat_program::{
    FlatArrayFold, FlatArrayLoop, FlatBlock, FlatFor, FlatMatch, FlatMatchArm, FlatOp,
    FlatOptionMap,
};
use crate::ir::flat_type::FlatType;
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_block::IrBlock;
use crate::ir::value_id::{ValueId, ValueIdCounter};

/// Copies a block with fresh names, so the copy shares none of the names
/// it binds, states among them, with the original or any other copy. A name
/// that has an argument is read as the argument in the copy. Any other name
/// the block reads or writes without binding it is read as it is.
pub struct Freshener<'a> {
    value_ids: &'a mut ValueIdCounter,
    /// The name in the copy for every name that has an argument, which is
    /// the argument, and for every name copied so far, which is fresh.
    names: HashMap<ValueId, ValueId>,
}

impl<'a> Freshener<'a> {
    /// A freshener that reads the argument for each name that has one.
    pub fn new(value_ids: &'a mut ValueIdCounter, arguments: HashMap<ValueId, ValueId>) -> Self {
        Freshener {
            value_ids,
            names: arguments,
        }
    }

    fn name(&self, name: ValueId) -> ValueId {
        self.names.get(&name).copied().unwrap_or(name)
    }

    fn fresh_binder<T: Clone>(&mut self, binder: &IrBinder<T>) -> IrBinder<T> {
        let var = self.value_ids.next();
        self.names.insert(binder.var, var);
        IrBinder {
            var,
            typ: binder.typ.clone(),
        }
    }

    /// Copy the arms of a match, each pattern binding fresh names, and its
    /// subject.
    fn freshen_match(&mut self, match_: &FlatMatch) -> FlatMatch {
        FlatMatch {
            subject: self.name(match_.subject),
            arms: match_
                .arms
                .iter()
                .map(|arm| {
                    let mut pattern = arm.pattern.clone();
                    pattern.for_each_binding_mut(&mut |binding| {
                        if let Pattern::Binding(binder) = binding {
                            *binder = self.fresh_binder(binder);
                        }
                    });
                    FlatMatchArm {
                        pattern,
                        body: self.freshen_block(&arm.body),
                    }
                })
                .collect(),
        }
    }

    pub fn freshen_block(&mut self, block: &FlatBlock) -> FlatBlock {
        let bindings = block
            .bindings
            .iter()
            .map(|binding| self.freshen_binding(binding))
            .collect();
        IrBlock {
            bindings,
            result: self.name(block.result),
        }
    }

    fn freshen_binding(
        &mut self,
        binding: &IrBinding<FlatType, FlatOp>,
    ) -> IrBinding<FlatType, FlatOp> {
        let op = match &binding.op {
            FlatOp::Match(match_) => FlatOp::Match(self.freshen_match(match_)),
            FlatOp::HtmlFor(FlatFor {
                var,
                array,
                key,
                body,
            }) => {
                let array = self.name(*array);
                let key = key.map(|key| self.name(key));
                let var = var.as_ref().map(|binder| self.fresh_binder(binder));
                FlatOp::HtmlFor(FlatFor {
                    var,
                    array,
                    key,
                    body: self.freshen_block(body),
                })
            }
            FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body,
            }) => {
                let array = self.name(*array);
                let var = self.fresh_binder(var);
                FlatOp::ArrayLoop(FlatArrayLoop {
                    kind: *kind,
                    var,
                    array,
                    body: self.freshen_block(body),
                })
            }
            FlatOp::ArrayFold(FlatArrayFold {
                acc,
                var,
                array,
                init,
                body,
            }) => {
                let array = self.name(*array);
                let init = self.name(*init);
                let acc = self.fresh_binder(acc);
                let var = self.fresh_binder(var);
                FlatOp::ArrayFold(FlatArrayFold {
                    acc,
                    var,
                    array,
                    init,
                    body: self.freshen_block(body),
                })
            }
            FlatOp::OptionMap(FlatOptionMap {
                kind,
                var,
                option,
                body,
            }) => {
                let option = self.name(*option);
                let var = self.fresh_binder(var);
                FlatOp::OptionMap(FlatOptionMap {
                    kind: *kind,
                    var,
                    option,
                    body: self.freshen_block(body),
                })
            }
            op => {
                let mut op = op.clone();
                op.for_each_operand_mut(&mut |operand| *operand = self.name(*operand));
                op
            }
        };
        IrBinding {
            binder: self.fresh_binder(&binding.binder),
            op,
        }
    }
}
