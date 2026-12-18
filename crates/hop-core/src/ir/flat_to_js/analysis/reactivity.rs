use std::collections::{HashMap, HashSet};

use crate::ir::flat_program::{
    FlatArrayFold, FlatArrayLoop, FlatBinding, FlatBlock, FlatMatchArm, FlatOp, FlatOptionMap,
    FlatProgram,
};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::value_id::ValueId;

use super::types::Types;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum MatchKind {
    Plain,
    Data,
    Fixed,
    Tracked,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum LoopKind {
    Static,
    StaticItems,
    TrackedItems,
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Computation {
    Memo,
    Show,
}

#[derive(Default)]
pub struct Reactivity {
    tracked: HashSet<ValueId>,
    statics: HashSet<ValueId>,
    matches: HashMap<ValueId, MatchKind>,
    loops: HashMap<ValueId, LoopKind>,
    computations: HashMap<ValueId, (Computation, Vec<ValueId>)>,
}

impl Reactivity {
    pub fn is_tracked(&self, var: ValueId) -> bool {
        self.tracked.contains(&var)
    }

    pub fn is_static(&self, var: ValueId) -> bool {
        self.statics.contains(&var)
    }

    pub fn match_kind(&self, var: ValueId) -> MatchKind {
        self.matches[&var]
    }

    pub fn loop_kind(&self, var: ValueId) -> LoopKind {
        self.loops[&var]
    }

    pub fn computation(&self, var: ValueId) -> Option<Computation> {
        self.computations
            .get(&var)
            .map(|(computation, _)| *computation)
    }

    pub fn sources(&self, var: ValueId) -> &[ValueId] {
        &self.computations[&var].1
    }

    fn note_source(&self, var: ValueId, out: &mut Vec<ValueId>) {
        if self.is_tracked(var) && !out.contains(&var) {
            out.push(var);
        }
    }

    fn block_sources(&self, block: &FlatBlock, out: &mut Vec<ValueId>) {
        for binding in &block.bindings {
            binding
                .op
                .for_each_operand(&mut |var| self.note_source(var, out));
            match &binding.op {
                FlatOp::Match(match_) => {
                    for arm in &match_.arms {
                        self.block_sources(&arm.body, out);
                    }
                }
                FlatOp::ArrayLoop(FlatArrayLoop { body, .. })
                | FlatOp::ArrayFold(FlatArrayFold { body, .. })
                | FlatOp::OptionMap(FlatOptionMap { body, .. }) => self.block_sources(body, out),
                _ => {}
            }
        }
        self.note_source(block.result, out);
    }
}

pub fn analyze(
    program: &FlatProgram,
    types: &Types,
    injective_keys: &HashSet<ValueId>,
) -> Reactivity {
    let mut pass = Pass {
        types,
        injective_keys,
        states: HashSet::new(),
        reactivity: Reactivity::default(),
    };
    for function in &program.functions {
        if function.modifier == IrModifier::Test {
            continue;
        }
        let reactive =
            function.modifier == IrModifier::State || function.return_type == FlatType::Html;
        for parameter in &function.parameters {
            pass.bind(parameter.binder.var, &parameter.binder.typ, reactive);
        }
        pass.block(&function.body, reactive);
    }
    for lambda in &program.lambdas {
        let reactive = lambda.modifier == IrModifier::State || lambda.return_type == FlatType::Html;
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

struct Pass<'a> {
    types: &'a Types,
    injective_keys: &'a HashSet<ValueId>,
    states: HashSet<ValueId>,
    reactivity: Reactivity,
}

impl Pass<'_> {
    fn bind(&mut self, var: ValueId, typ: &FlatType, reactive: bool) {
        if reactive && matches!(typ, FlatType::Data(_)) {
            self.reactivity.tracked.insert(var);
        }
    }

    fn block(&mut self, block: &FlatBlock, reactive: bool) {
        for binding in &block.bindings {
            match &binding.op {
                FlatOp::Match(match_) => {
                    let fixed = reactive && !self.reactivity.is_tracked(match_.subject);
                    let data = reactive
                        && matches!(binding.binder.typ, FlatType::Data(_))
                        && match_.arms.iter().all(|arm| self.only_data(arm));
                    let mut sources = Vec::new();
                    if data {
                        self.reactivity.note_source(match_.subject, &mut sources);
                        for arm in &match_.arms {
                            self.reactivity.block_sources(&arm.body, &mut sources);
                        }
                    }
                    let constant = data && sources.is_empty();
                    let kind = match (reactive && !constant, data, fixed) {
                        (false, _, _) => MatchKind::Plain,
                        (true, true, _) => MatchKind::Data,
                        (true, false, true) => MatchKind::Fixed,
                        (true, false, false) => MatchKind::Tracked,
                    };
                    self.reactivity.matches.insert(binding.binder.var, kind);
                    for arm in &match_.arms {
                        arm.pattern.for_each_binding(&mut |binder| {
                            if fixed {
                                self.reactivity.statics.insert(binder.var);
                            }
                            if kind == MatchKind::Tracked {
                                self.reactivity.tracked.insert(binder.var);
                            }
                        });
                        self.block(&arm.body, reactive && !data);
                    }
                    if constant {
                        self.reactivity.statics.insert(binding.binder.var);
                        continue;
                    }
                    if data {
                        self.reactivity
                            .computations
                            .insert(binding.binder.var, (Computation::Memo, sources));
                    }
                }
                FlatOp::State(_) => {
                    self.states.insert(binding.binder.var);
                }
                FlatOp::HtmlFor(for_) => {
                    let kind = if !self.reactivity.is_tracked(for_.array)
                        && for_.key.is_none_or(|key| !self.reactivity.is_tracked(key))
                    {
                        LoopKind::Static
                    } else if for_
                        .key
                        .is_some_and(|key| self.injective_keys.contains(&key))
                    {
                        LoopKind::StaticItems
                    } else {
                        LoopKind::TrackedItems
                    };
                    self.reactivity.loops.insert(binding.binder.var, kind);
                    if let Some(binder) = &for_.var {
                        if kind == LoopKind::TrackedItems {
                            self.reactivity.tracked.insert(binder.var);
                        } else {
                            self.reactivity.statics.insert(binder.var);
                        }
                    }
                    self.block(&for_.body, true);
                }
                FlatOp::ArrayLoop(FlatArrayLoop { body, .. })
                | FlatOp::ArrayFold(FlatArrayFold { body, .. })
                | FlatOp::OptionMap(FlatOptionMap { body, .. }) => {
                    self.block(body, false);
                    if reactive {
                        let mut sources = Vec::new();
                        binding.op.for_each_operand(&mut |var| {
                            self.reactivity.note_source(var, &mut sources);
                        });
                        self.reactivity.block_sources(body, &mut sources);
                        if sources.is_empty() {
                            self.reactivity.statics.insert(binding.binder.var);
                        } else {
                            self.reactivity.tracked.insert(binding.binder.var);
                            self.reactivity
                                .computations
                                .insert(binding.binder.var, (Computation::Memo, sources));
                        }
                    }
                    continue;
                }
                FlatOp::Data(IrDataOp::TupleIndex(state, 1))
                    if reactive && self.states.contains(state) =>
                {
                    self.reactivity.statics.insert(binding.binder.var);
                    continue;
                }
                FlatOp::Interval(..) | FlatOp::KeydownListener(_) => {
                    if reactive {
                        self.reactivity.statics.insert(binding.binder.var);
                    }
                    continue;
                }
                FlatOp::Data(_)
                | FlatOp::Call(..)
                | FlatOp::Island(..)
                | FlatOp::Lambda(..)
                | FlatOp::Apply(..)
                    if reactive && self.computes_constant(binding) =>
                {
                    self.reactivity.statics.insert(binding.binder.var);
                    continue;
                }
                FlatOp::Data(_)
                | FlatOp::Call(..)
                | FlatOp::Island(..)
                | FlatOp::Lambda(..)
                | FlatOp::Apply(..)
                | FlatOp::AssertEq(..)
                | FlatOp::HtmlText(_)
                | FlatOp::HtmlSlot(_)
                | FlatOp::HtmlSeparator
                | FlatOp::HtmlEscape(_)
                | FlatOp::HtmlConcat(_)
                | FlatOp::HtmlElement(_) => {}
            }
            self.bind(binding.binder.var, &binding.binder.typ, reactive);
            let lifted = match &binding.op {
                FlatOp::Data(_) | FlatOp::Lambda(..) => true,
                FlatOp::Call(id, _) | FlatOp::Island(id, _) => !self.types.is_render_function(*id),
                FlatOp::Apply(closure, _) => !self.types.is_render_closure(*closure),
                _ => false,
            };
            if reactive && lifted {
                let mut sources = Vec::new();
                binding
                    .op
                    .for_each_operand(&mut |var| self.reactivity.note_source(var, &mut sources));
                let computation = match binding.binder.typ {
                    FlatType::Data(_) => Some(Computation::Memo),
                    FlatType::Html if sources.is_empty() => None,
                    FlatType::Html => Some(Computation::Show),
                };
                if let Some(computation) = computation {
                    self.reactivity
                        .computations
                        .insert(binding.binder.var, (computation, sources));
                }
            }
        }
    }

    fn only_data(&self, arm: &FlatMatchArm) -> bool {
        let data = |typ: &FlatDataType| {
            !matches!(typ, FlatDataType::Function(signature)
                if (signature.modifier == IrModifier::State || *signature.result == FlatType::Html))
        };
        let mut binds_data = true;
        arm.pattern
            .for_each_binding(&mut |binder| binds_data &= data(&binder.typ));
        binds_data
            && arm.body.bindings.iter().all(|binding| {
                let FlatType::Data(typ) = &binding.binder.typ else {
                    return false;
                };
                data(typ)
                    && match &binding.op {
                        FlatOp::Data(_)
                        | FlatOp::Lambda(..)
                        | FlatOp::ArrayLoop(_)
                        | FlatOp::ArrayFold(_)
                        | FlatOp::OptionMap(_) => true,
                        FlatOp::Call(id, _) | FlatOp::Island(id, _) => {
                            !self.types.is_render_function(*id)
                        }
                        FlatOp::Apply(closure, _) => !self.types.is_render_closure(*closure),
                        FlatOp::Match(match_) => match_.arms.iter().all(|arm| self.only_data(arm)),
                        FlatOp::State(_)
                        | FlatOp::Interval(..)
                        | FlatOp::KeydownListener(_)
                        | FlatOp::AssertEq(..)
                        | FlatOp::HtmlText(_)
                        | FlatOp::HtmlSlot(_)
                        | FlatOp::HtmlSeparator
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
            FlatOp::Call(id, _) | FlatOp::Island(id, _) => !self.types.is_render_function(*id),
            FlatOp::Apply(closure, _) => !self.types.is_render_closure(*closure),
            _ => false,
        };
        let mut constant = pure;
        binding.op.for_each_operand(&mut |operand| {
            constant &= !self.reactivity.is_tracked(operand);
        });
        constant
    }
}
