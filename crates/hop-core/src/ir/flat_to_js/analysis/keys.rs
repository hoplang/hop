use std::collections::HashSet;

use crate::ir::flat_program::{FlatOp, FlatProgram};
use crate::ir::lambda_id::LambdaId;
use crate::ir::value_id::ValueId;

use super::for_each_block;

pub fn injective_keys(program: &FlatProgram) -> HashSet<ValueId> {
    let identity_lambdas: HashSet<LambdaId> = program
        .lambdas
        .iter()
        .filter(|lambda| {
            lambda.body.bindings.is_empty()
                && matches!(lambda.parameters.as_slice(), [parameter]
                    if parameter.var == lambda.body.result)
        })
        .map(|lambda| lambda.id)
        .collect();
    let mut keys = HashSet::new();
    for_each_block(program, &mut |block| {
        for binding in &block.bindings {
            if let FlatOp::Lambda(id, _) = &binding.op
                && identity_lambdas.contains(id)
            {
                keys.insert(binding.binder.var);
            }
        }
    });
    keys
}
