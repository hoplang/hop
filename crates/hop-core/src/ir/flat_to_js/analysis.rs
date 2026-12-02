use std::collections::{HashMap, HashSet};

use crate::ir::flat_html_element::FlatHtmlElement;
use crate::ir::flat_program::{FlatBinding, FlatBlock, FlatFor, FlatMatchArm, FlatOp, FlatProgram};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::function_id::FunctionId;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::lambda_id::LambdaId;
use crate::ir::value_id::ValueId;

#[derive(Default)]
pub struct Analysis {
    pub accessors: HashSet<ValueId>,
    pub statics: HashSet<ValueId>,
    pub render_closures: HashSet<ValueId>,
    pub data_types: HashMap<ValueId, FlatDataType>,
    pub data_matches: HashSet<ValueId>,
    pub templated: HashMap<ValueId, FlatOp>,
    pub templates: Vec<(ValueId, FlatHtmlElement)>,
    pub template_indices: HashMap<ValueId, usize>,
    pub literals: HashMap<ValueId, IrDataOp>,
    render_functions: HashSet<FunctionId>,
    identity_lambdas: HashSet<LambdaId>,
    injective_keys: HashSet<ValueId>,
}

pub fn analyze(program: &FlatProgram) -> Analysis {
    let mut analysis = Analysis {
        render_functions: (program.functions.iter())
            .filter(|function| function.modifier == IrModifier::Render)
            .map(|function| function.function.id)
            .collect(),
        identity_lambdas: (program.lambdas.iter())
            .filter(|lambda| {
                lambda.body.bindings.is_empty()
                    && matches!(lambda.parameters.as_slice(), [parameter]
                        if parameter.var == lambda.body.result)
            })
            .map(|lambda| lambda.id)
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
        let mut consumers = HashMap::new();
        let mut elements = HashSet::new();
        for binding in &block.bindings {
            let var = binding.binder.var;
            match &binding.op {
                FlatOp::HtmlElement(element) => {
                    if let Some(children) = element.children {
                        consumers.insert(children, var);
                    }
                    elements.insert(var);
                }
                FlatOp::HtmlConcat(parts) => {
                    for part in parts {
                        consumers.insert(*part, var);
                    }
                }
                FlatOp::Data(op @ (IrDataOp::StringLiteral(_) | IrDataOp::BoolLiteral(_))) => {
                    self.literals.insert(var, op.clone());
                }
                _ => {}
            }
        }
        for binding in &block.bindings {
            if let FlatOp::HtmlText(_)
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_) = &binding.op
            {
                let mut consumer = consumers.get(&binding.binder.var);
                while let Some(var) = consumer {
                    if elements.contains(var) {
                        (self.templated).insert(binding.binder.var, binding.op.clone());
                        break;
                    }
                    consumer = consumers.get(var);
                }
            }
        }
        for binding in &block.bindings {
            if let FlatOp::HtmlElement(element) = &binding.op
                && !self.templated.contains_key(&binding.binder.var)
            {
                let var = binding.binder.var;
                self.template_indices.insert(var, self.templates.len());
                self.templates.push((var, element.clone()));
            }
        }
        for binding in &block.bindings {
            if let FlatOp::Lambda(id, _) = &binding.op
                && self.identity_lambdas.contains(id)
            {
                self.injective_keys.insert(binding.binder.var);
            }
            match &binding.op {
                FlatOp::Match(match_) => {
                    let fixed = reactive && !self.accessors.contains(&match_.subject);
                    let data = reactive
                        && !fixed
                        && matches!(binding.binder.typ, FlatType::Data(_))
                        && (match_.arms.iter()).all(|arm| self.only_data(arm));
                    if data {
                        self.data_matches.insert(binding.binder.var);
                    }
                    for arm in &match_.arms {
                        (arm.pattern).for_each_binding(&mut |binder| {
                            if fixed {
                                self.statics.insert(binder.var);
                            }
                            self.bind_data(binder.var, &binder.typ, reactive && !fixed && !data);
                        });
                        self.block(&arm.body, reactive && !data);
                    }
                }
                FlatOp::Cell(initial) => self.block(initial, false),
                FlatOp::HtmlFor(for_) => {
                    let fixed = self.static_loop(for_)
                        || (for_.key).is_some_and(|key| self.injective_keys.contains(&key));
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
                        FlatOp::Call(id, _) => !self.render_functions.contains(id),
                        FlatOp::Apply(closure, _) => !self.render_closures.contains(closure),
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
