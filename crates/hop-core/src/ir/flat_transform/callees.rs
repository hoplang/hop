use std::collections::BTreeSet;

use crate::ir::flat_program::{
    FlatArrayFold, FlatArrayLoop, FlatBlock, FlatFor, FlatLambda, FlatOp, FlatOptionMap,
    FlatProgram,
};
use crate::ir::function_id::FunctionId;
use crate::ir::lambda_id::LambdaId;

pub fn collect_callees(
    block: &FlatBlock,
    lambdas: &[FlatLambda],
    created: &mut BTreeSet<LambdaId>,
    out: &mut BTreeSet<FunctionId>,
) {
    for binding in &block.bindings {
        match &binding.op {
            FlatOp::Call(function, ..) | FlatOp::Island(function, ..) => {
                out.insert(*function);
            }
            FlatOp::Match(match_) => {
                for arm in &match_.arms {
                    collect_callees(&arm.body, lambdas, created, out);
                }
            }
            FlatOp::HtmlFor(FlatFor { body, .. }) => collect_callees(body, lambdas, created, out),
            FlatOp::ArrayLoop(FlatArrayLoop { body, .. })
            | FlatOp::ArrayFold(FlatArrayFold { body, .. })
            | FlatOp::OptionMap(FlatOptionMap { body, .. }) => {
                collect_callees(body, lambdas, created, out);
            }
            FlatOp::Lambda(id, _) => {
                if created.insert(*id) {
                    let lambda = lambdas.iter().find(|lambda| lambda.id == *id).unwrap();
                    collect_callees(&lambda.body, lambdas, created, out);
                }
            }
            FlatOp::Data(_)
            | FlatOp::State(_)
            | FlatOp::AssertEq(..)
            | FlatOp::Interval(..)
            | FlatOp::KeydownListener(_)
            | FlatOp::HtmlText(_)
            | FlatOp::HtmlSlot(_)
            | FlatOp::HtmlSeparator
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_)
            | FlatOp::Apply(..) => {}
        }
    }
}

pub fn reachable_functions_and_lambdas<'a>(
    program: &'a FlatProgram,
    roots: impl IntoIterator<Item = &'a FlatBlock>,
) -> (BTreeSet<FunctionId>, BTreeSet<LambdaId>) {
    let mut reached = BTreeSet::new();
    let mut created = BTreeSet::new();
    for root in roots {
        collect_callees(root, &program.lambdas, &mut created, &mut reached);
    }
    let mut pending: Vec<FunctionId> = reached.iter().copied().collect();
    while let Some(id) = pending.pop() {
        let mut callees = BTreeSet::new();
        let function = program
            .functions
            .iter()
            .find(|function| function.function.id == id)
            .unwrap();
        collect_callees(&function.body, &program.lambdas, &mut created, &mut callees);
        for callee in callees {
            if reached.insert(callee) {
                pending.push(callee);
            }
        }
    }
    (reached, created)
}
