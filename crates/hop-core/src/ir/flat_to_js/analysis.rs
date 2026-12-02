use std::collections::{HashMap, HashSet};

use crate::ir::flat_program::{FlatBinding, FlatBlock, FlatFor, FlatOp, FlatProgram};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::function_id::FunctionId;
use crate::ir::value_id::ValueId;

#[derive(Default)]
pub struct Analysis {
    pub accessors: HashSet<ValueId>,
    pub statics: HashSet<ValueId>,
    pub render_closures: HashSet<ValueId>,
    pub data_types: HashMap<ValueId, FlatDataType>,
    render_functions: HashSet<FunctionId>,
}

pub fn analyze(program: &FlatProgram) -> Analysis {
    let mut analysis = Analysis {
        render_functions: (program.functions.iter())
            .filter(|function| function.modifier == IrModifier::Render)
            .map(|function| function.function.id)
            .collect(),
        ..Analysis::default()
    };
    for function in &program.functions {
        if function.modifier == IrModifier::Test {
            continue;
        }
        let reactive = function.modifier == IrModifier::Render;
        for parameter in &function.parameters {
            analysis.bind(parameter.binder.var, &parameter.binder.typ, reactive);
        }
        analysis.block(&function.body, reactive);
    }
    for lambda in &program.lambdas {
        let reactive = lambda.modifier == IrModifier::Render;
        for capture in &lambda.captures {
            analysis.bind(capture.var, &capture.typ, reactive);
        }
        for parameter in &lambda.parameters {
            analysis.bind(parameter.var, &parameter.typ, reactive);
        }
        analysis.block(&lambda.body, reactive);
    }
    for entry in &program.entrypoints {
        for parameter in &entry.parameters {
            analysis.statics.insert(parameter.binder.var);
            analysis.bind_data(parameter.binder.var, &parameter.binder.typ, false);
        }
        analysis.block(&entry.body, true);
    }
    analysis
}

impl Analysis {
    fn bind(&mut self, var: ValueId, typ: &FlatType, reactive: bool) {
        if let FlatType::Data(data) = typ {
            self.bind_data(var, data, reactive);
        }
    }

    fn bind_data(&mut self, var: ValueId, typ: &FlatDataType, reactive: bool) {
        if reactive {
            self.accessors.insert(var);
        }
        if let FlatDataType::Function(signature) = typ
            && signature.modifier == IrModifier::Render
        {
            self.render_closures.insert(var);
        }
        self.data_types.insert(var, typ.clone());
    }

    fn block(&mut self, block: &FlatBlock, reactive: bool) {
        for binding in &block.bindings {
            match &binding.op {
                FlatOp::Match(match_) => {
                    let fixed = reactive && !self.accessors.contains(&match_.subject);
                    for arm in &match_.arms {
                        (arm.pattern).for_each_binding(&mut |binder| {
                            if fixed {
                                self.statics.insert(binder.var);
                            }
                            self.bind_data(binder.var, &binder.typ, reactive && !fixed);
                        });
                        self.block(&arm.body, reactive);
                    }
                }
                FlatOp::Cell(initial) => self.block(initial, false),
                FlatOp::HtmlFor(for_) => {
                    let fixed = self.static_loop(for_);
                    if let Some(binder) = &for_.var {
                        if fixed {
                            self.statics.insert(binder.var);
                        }
                        self.bind_data(binder.var, &binder.typ, !fixed);
                    }
                    self.block(&for_.body, true);
                }
                FlatOp::Data(_) | FlatOp::Call(..) | FlatOp::Lambda(..) | FlatOp::Apply(..)
                    if reactive && self.computes_constant(binding) =>
                {
                    self.statics.insert(binding.binder.var);
                    self.bind(binding.binder.var, &binding.binder.typ, false);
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

    pub fn static_loop(&self, for_: &FlatFor) -> bool {
        !self.accessors.contains(&for_.array)
            && (for_.key).is_none_or(|key| !self.accessors.contains(&key))
    }

    fn computes_constant(&self, binding: &FlatBinding) -> bool {
        if !matches!(binding.binder.typ, FlatType::Data(_)) {
            return false;
        }
        let pure = match &binding.op {
            FlatOp::Data(_) | FlatOp::Lambda(..) => true,
            FlatOp::Call(id, _) => !self.render_functions.contains(id),
            FlatOp::Apply(closure, _) => !self.render_closures.contains(closure),
            _ => false,
        };
        let mut constant = pure;
        (binding.op)
            .for_each_operand(&mut |operand| constant &= !self.accessors.contains(&operand));
        constant
    }
}
