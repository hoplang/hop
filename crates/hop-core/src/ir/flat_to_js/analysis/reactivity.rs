use std::collections::HashSet;

use crate::ir::flat_program::{FlatBinding, FlatBlock, FlatFor, FlatMatchArm, FlatOp, FlatProgram};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::value_id::ValueId;

use super::types::Types;

#[derive(Default)]
pub struct Reactivity {
    pub accessors: HashSet<ValueId>,
    pub statics: HashSet<ValueId>,
    pub data_matches: HashSet<ValueId>,
}

pub fn analyze(
    program: &FlatProgram,
    types: &Types,
    injective_keys: &HashSet<ValueId>,
) -> Reactivity {
    let mut pass = Pass {
        types,
        injective_keys,
        cells: HashSet::new(),
        reactivity: Reactivity::default(),
    };
    for function in &program.functions {
        if function.modifier == IrModifier::Test {
            continue;
        }
        let reactive = function.modifier == IrModifier::Render;
        for parameter in &function.parameters {
            pass.bind(parameter.binder.var, &parameter.binder.typ, reactive);
        }
        pass.block(&function.body, reactive);
    }
    for lambda in &program.lambdas {
        let reactive = lambda.modifier == IrModifier::Render;
        for binder in lambda.captures.iter().chain(&lambda.parameters) {
            pass.bind(binder.var, &binder.typ, reactive);
        }
        pass.block(&lambda.body, reactive);
    }
    for entry in &program.entrypoints {
        for parameter in &entry.parameters {
            pass.reactivity.statics.insert(parameter.binder.var);
        }
        pass.block(&entry.body, true);
    }
    pass.reactivity
}

impl Reactivity {
    pub fn sources(&self, block: &FlatBlock, out: &mut Vec<ValueId>) {
        let note = |out: &mut Vec<ValueId>, var: ValueId| {
            if self.accessors.contains(&var) && !out.contains(&var) {
                out.push(var);
            }
        };
        for binding in &block.bindings {
            binding.op.for_each_operand(&mut |var| note(out, var));
            if let FlatOp::Match(match_) = &binding.op {
                for arm in &match_.arms {
                    self.sources(&arm.body, out);
                }
            }
        }
        note(out, block.result);
    }

    pub fn static_loop(&self, for_: &FlatFor) -> bool {
        !self.accessors.contains(&for_.array)
            && (for_.key).is_none_or(|key| !self.accessors.contains(&key))
    }
}

struct Pass<'a> {
    types: &'a Types,
    injective_keys: &'a HashSet<ValueId>,
    cells: HashSet<ValueId>,
    reactivity: Reactivity,
}

impl Pass<'_> {
    fn bind(&mut self, var: ValueId, typ: &FlatType, reactive: bool) {
        if reactive && matches!(typ, FlatType::Data(_)) {
            self.reactivity.accessors.insert(var);
        }
    }

    fn block(&mut self, block: &FlatBlock, reactive: bool) {
        for binding in &block.bindings {
            match &binding.op {
                FlatOp::Match(match_) => {
                    let fixed = reactive && !self.reactivity.accessors.contains(&match_.subject);
                    let data = reactive
                        && !fixed
                        && matches!(binding.binder.typ, FlatType::Data(_))
                        && (match_.arms.iter()).all(|arm| self.only_data(arm));
                    if data {
                        self.reactivity.data_matches.insert(binding.binder.var);
                    }
                    for arm in &match_.arms {
                        (arm.pattern).for_each_binding(&mut |binder| {
                            if fixed {
                                self.reactivity.statics.insert(binder.var);
                            }
                            if reactive && !fixed && !data {
                                self.reactivity.accessors.insert(binder.var);
                            }
                        });
                        self.block(&arm.body, reactive && !data);
                    }
                }
                FlatOp::Cell(initial) => {
                    self.cells.insert(binding.binder.var);
                    self.block(initial, false);
                }
                FlatOp::HtmlFor(for_) => {
                    let fixed = self.reactivity.static_loop(for_)
                        || (for_.key).is_some_and(|key| self.injective_keys.contains(&key));
                    if let Some(binder) = &for_.var {
                        if fixed {
                            self.reactivity.statics.insert(binder.var);
                        } else {
                            self.reactivity.accessors.insert(binder.var);
                        }
                    }
                    self.block(&for_.body, true);
                }
                FlatOp::Data(IrDataOp::TupleIndex(cell, 1))
                    if reactive && self.cells.contains(cell) =>
                {
                    self.reactivity.statics.insert(binding.binder.var);
                    continue;
                }
                FlatOp::Data(_) | FlatOp::Call(..) | FlatOp::Lambda(..) | FlatOp::Apply(..)
                    if reactive && self.computes_constant(binding) =>
                {
                    self.reactivity.statics.insert(binding.binder.var);
                    continue;
                }
                FlatOp::Data(_)
                | FlatOp::Call(..)
                | FlatOp::Lambda(..)
                | FlatOp::Apply(..)
                | FlatOp::AssertEq(..)
                | FlatOp::HtmlText(_)
                | FlatOp::HtmlEscape(_)
                | FlatOp::HtmlConcat(_)
                | FlatOp::HtmlElement(_) => {}
            }
            self.bind(binding.binder.var, &binding.binder.typ, reactive);
        }
    }

    fn only_data(&self, arm: &FlatMatchArm) -> bool {
        let data = |typ: &FlatDataType| {
            !matches!(typ, FlatDataType::Function(signature)
                if signature.modifier == IrModifier::Render)
        };
        let mut binds_data = true;
        (arm.pattern).for_each_binding(&mut |binder| binds_data &= data(&binder.typ));
        binds_data
            && (arm.body.bindings.iter()).all(|binding| {
                let FlatType::Data(typ) = &binding.binder.typ else {
                    return false;
                };
                data(typ)
                    && match &binding.op {
                        FlatOp::Data(_) | FlatOp::Lambda(..) => true,
                        FlatOp::Call(id, _) => !self.types.render_functions.contains(id),
                        FlatOp::Apply(closure, _) => !self.types.render_closures.contains(closure),
                        FlatOp::Match(match_) => {
                            (match_.arms.iter()).all(|arm| self.only_data(arm))
                        }
                        FlatOp::Cell(_)
                        | FlatOp::AssertEq(..)
                        | FlatOp::HtmlText(_)
                        | FlatOp::HtmlEscape(_)
                        | FlatOp::HtmlConcat(_)
                        | FlatOp::HtmlElement(_)
                        | FlatOp::HtmlFor(_) => false,
                    }
            })
    }

    fn computes_constant(&self, binding: &FlatBinding) -> bool {
        if !matches!(binding.binder.typ, FlatType::Data(_)) {
            return false;
        }
        let pure = match &binding.op {
            FlatOp::Data(_) | FlatOp::Lambda(..) => true,
            FlatOp::Call(id, _) => !self.types.render_functions.contains(id),
            FlatOp::Apply(closure, _) => !self.types.render_closures.contains(closure),
            _ => false,
        };
        let mut constant = pure;
        (binding.op).for_each_operand(&mut |operand| {
            constant &= !self.reactivity.accessors.contains(&operand);
        });
        constant
    }
}
