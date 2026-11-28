use std::collections::{HashMap, HashSet};

use crate::ir::flat_program::{FlatBlock, FlatOp, FlatProgram};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::value_id::ValueId;

#[derive(Default)]
pub struct Analysis {
    pub accessors: HashSet<ValueId>,
    pub render_closures: HashSet<ValueId>,
    pub data_types: HashMap<ValueId, FlatDataType>,
}

pub fn is_reactive(modifier: IrModifier, result: &FlatType) -> bool {
    modifier == IrModifier::Render || *result == FlatType::Html
}

pub fn analyze(program: &FlatProgram) -> Analysis {
    let mut analysis = Analysis::default();
    for function in &program.functions {
        if function.modifier == IrModifier::Test {
            continue;
        }
        let reactive = is_reactive(function.modifier, &function.return_type);
        for parameter in &function.parameters {
            analysis.bind(parameter.binder.var, &parameter.binder.typ, reactive);
        }
        analysis.block(&function.body, reactive);
    }
    for lambda in &program.lambdas {
        let reactive = is_reactive(lambda.modifier, &lambda.return_type);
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
            analysis.bind_data(parameter.binder.var, &parameter.binder.typ, true);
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
            && is_reactive(signature.modifier, &signature.result)
        {
            self.render_closures.insert(var);
        }
        self.data_types.insert(var, typ.clone());
    }

    fn block(&mut self, block: &FlatBlock, reactive: bool) {
        for binding in &block.bindings {
            match &binding.op {
                FlatOp::Match(match_) => {
                    for arm in &match_.arms {
                        (arm.pattern).for_each_binding(&mut |binder| {
                            self.bind_data(binder.var, &binder.typ, reactive);
                        });
                        self.block(&arm.body, reactive);
                    }
                }
                FlatOp::Cell(initial) => self.block(initial, false),
                FlatOp::HtmlFor(for_) => {
                    if let Some(binder) = &for_.var {
                        self.bind_data(binder.var, &binder.typ, true);
                    }
                    if let Some(key) = &for_.key {
                        self.block(key, false);
                    }
                    self.block(&for_.body, true);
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
}
