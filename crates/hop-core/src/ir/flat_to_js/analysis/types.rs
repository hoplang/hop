use std::collections::{HashMap, HashSet};

use crate::ir::flat_program::{FlatOp, FlatProgram};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::function_id::FunctionId;
use crate::ir::value_id::ValueId;

use super::for_each_block;

#[derive(Default)]
pub struct Types {
    render_functions: HashSet<FunctionId>,
    render_closures: HashSet<ValueId>,
    data: HashMap<ValueId, FlatDataType>,
}

impl Types {
    pub fn is_render_function(&self, id: FunctionId) -> bool {
        self.render_functions.contains(&id)
    }

    pub fn is_render_closure(&self, var: ValueId) -> bool {
        self.render_closures.contains(&var)
    }

    pub fn data_type(&self, var: ValueId) -> &FlatDataType {
        &self.data[&var]
    }
}

pub fn analyze(program: &FlatProgram) -> Types {
    let mut types = Types {
        render_functions: program
            .functions
            .iter()
            .filter(|function| {
                function.modifier == IrModifier::State || function.return_type == FlatType::Html
            })
            .map(|function| function.function.id)
            .collect(),
        ..Types::default()
    };
    for function in &program.functions {
        if function.modifier != IrModifier::Test {
            for parameter in &function.parameters {
                if let FlatType::Data(typ) = &parameter.binder.typ {
                    note(&mut types, parameter.binder.var, typ);
                }
            }
        }
    }
    for lambda in &program.lambdas {
        for binder in lambda.captures.iter().chain(&lambda.parameters) {
            if let FlatType::Data(typ) = &binder.typ {
                note(&mut types, binder.var, typ);
            }
        }
    }
    for entry in &program.entrypoints {
        for parameter in &entry.parameters {
            note(&mut types, parameter.binder.var, &parameter.binder.typ);
        }
    }
    for_each_block(program, &mut |block| {
        for binding in &block.bindings {
            if let FlatType::Data(typ) = &binding.binder.typ {
                note(&mut types, binding.binder.var, typ);
            }
            match &binding.op {
                FlatOp::Match(match_) => {
                    for arm in &match_.arms {
                        arm.pattern.for_each_binding(&mut |binder| {
                            note(&mut types, binder.var, &binder.typ);
                        });
                    }
                }
                FlatOp::HtmlFor(for_) => {
                    if let Some(binder) = &for_.var {
                        note(&mut types, binder.var, &binder.typ);
                    }
                }
                FlatOp::ArrayLoop(loop_) => note(&mut types, loop_.var.var, &loop_.var.typ),
                FlatOp::ArrayFold(fold) => {
                    note(&mut types, fold.acc.var, &fold.acc.typ);
                    note(&mut types, fold.var.var, &fold.var.typ);
                }
                FlatOp::OptionMap(map) => note(&mut types, map.var.var, &map.var.typ),
                FlatOp::Data(_)
                | FlatOp::Call(..)
                | FlatOp::Island(..)
                | FlatOp::Lambda(..)
                | FlatOp::Apply(..)
                | FlatOp::State(_)
                | FlatOp::Interval(..)
                | FlatOp::KeydownListener(_)
                | FlatOp::AssertEq(..)
                | FlatOp::HtmlText(_)
                | FlatOp::HtmlSlot(_)
                | FlatOp::HtmlSeparator
                | FlatOp::HtmlEscape(_)
                | FlatOp::HtmlConcat(_)
                | FlatOp::HtmlElement(_) => {}
            }
        }
    });
    types
}

fn note(types: &mut Types, var: ValueId, typ: &FlatDataType) {
    if let FlatDataType::Function(signature) = typ
        && (signature.modifier == IrModifier::State || *signature.result == FlatType::Html)
    {
        types.render_closures.insert(var);
    }
    types.data.insert(var, typ.clone());
}
