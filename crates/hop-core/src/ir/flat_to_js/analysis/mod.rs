mod folds;
mod keys;
mod reactivity;
mod templates;
mod types;
mod uses;

use crate::ir::flat_program::{FlatBlock, FlatProgram};
use crate::ir::flat_type::IrModifier;

pub use folds::Folds;
pub use reactivity::{Computation, LoopKind, MatchKind, Reactivity};
pub use templates::Templates;
pub use types::Types;

pub struct Analysis {
    pub types: Types,
    pub reactivity: Reactivity,
    pub templates: Templates,
    pub folds: Folds,
}

pub fn analyze(program: &FlatProgram) -> Analysis {
    let types = types::analyze(program);
    let injective_keys = keys::injective_keys(program);
    let reactivity = reactivity::analyze(program, &types, &injective_keys);
    let templates = templates::analyze(program);
    let uses = uses::analyze(program);
    let folds = folds::analyze(program, &reactivity, &uses, &templates);
    Analysis {
        types,
        reactivity,
        templates,
        folds,
    }
}

fn for_each_block(program: &FlatProgram, f: &mut impl FnMut(&FlatBlock)) {
    for function in &program.functions {
        if function.modifier != IrModifier::Test {
            function.body.for_each_block(f);
        }
    }
    for lambda in &program.lambdas {
        lambda.body.for_each_block(f);
    }
    for entry in &program.entrypoints {
        entry.body.for_each_block(f);
    }
}
