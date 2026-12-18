use std::collections::HashMap;

use crate::document::CheapString;
use crate::hop::typing::{Constructor, Literal, Pattern};
use crate::html::{BLOCKED_URL, encode_uri_component, url_filter};
use crate::ir::flat_html_element::FlatAttribute;
use crate::ir::flat_program::{
    FlatArrayFold, FlatArrayLoop, FlatBinding, FlatBlock, FlatEntrypoint, FlatFor, FlatFunction,
    FlatLambda, FlatMatch, FlatMatchArm, FlatOp, FlatOptionMap, FlatPattern, FlatProgram,
    OptionMapKind,
};
use crate::ir::flat_transform::freshener::Freshener;
use crate::ir::flat_type::{FlatType, IrModifier};
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_block::IrBlock;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::runtime::flat_evaluator::string_slice;
use crate::ir::value_id::{ValueId, ValueIdCounter};
use crate::symbols::field_name::FieldName;

/// A pass that evaluates the constant parts of every body at compile time.
///
/// - An op whose operands are constants becomes the constant it computes,
///   with the backend semantics.
/// - A field access on a record constructor reads the constructor's
///   operand, and a tuple index on a tuple constructor likewise.
/// - A match runs an arm in place of the match when the constructors of
///   the subject show that the arm matches and no arm before it does, and
///   what reads a name its pattern binds reads the constructor operand the
///   name binds.
/// - A string concat takes the parts of a nested concat as its own, drops
///   empty constants and merges adjacent constants. An html concat takes the
///   parts of a nested concat as its own, so an empty part goes. A concat of
///   one part is that part.
/// - An html concat is bound just before each reader that is not a concat,
///   not where it stands. A path reads Html at most once, so a path that
///   read the concat reads each of its parts once.
/// - An escape of a constant String without a carriage return is text. An
///   attribute whose value is a constant String or whose presence is a
///   constant true is a constant attribute, and one whose presence is a
///   constant false goes.
/// - An application of a closure bound earlier in the body runs a copy of
///   its lambda's body in place of the application, with fresh names, and
///   what reads a parameter reads the argument and what reads a capture
///   reads the name the closure captures. Only a lambda whose
///   body fits `APPLY_BUDGET` is copied, and only while the body
///   being evaluated has `APPLY_FUEL` left, which bounds how much copying
///   can grow a body.
///
/// A state is never constant, as a click may have set it. The bindings of
/// an arm or of a copy keep their names, which are unique, and the arm
/// runs in every invocation and the copy at every application, so a state
/// or an element among them is identified from one invocation to the next
/// as before.
///
/// A binding that turns out to be another name is dropped, and what read
/// it reads that name. The bindings nothing reads any more are left for
/// `eliminate_dead_bindings`.
///
/// One pass in binding order sees every operand's op before the op that
/// reads it, so nothing is left for a second pass.
pub fn perform_partial_evaluation(program: FlatProgram) -> FlatProgram {
    let FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        mut value_ids,
        function_ids,
    } = program;
    let declared = lambdas.clone();
    let functions = functions
        .into_iter()
        .map(|function| {
            let mut evaluator = Evaluator::new(&mut value_ids, &declared, function.modifier);
            FlatFunction {
                body: evaluator.block(function.body),
                ..function
            }
        })
        .collect();
    let lambdas = lambdas
        .into_iter()
        .map(|lambda| {
            let mut evaluator = Evaluator::new(&mut value_ids, &declared, lambda.modifier);
            FlatLambda {
                body: evaluator.block(lambda.body),
                ..lambda
            }
        })
        .collect();
    let entrypoints = entrypoints
        .into_iter()
        .map(|entrypoint| {
            let mut evaluator = Evaluator::new(&mut value_ids, &declared, entrypoint.modifier);
            FlatEntrypoint {
                body: evaluator.block(entrypoint.body),
                ..entrypoint
            }
        })
        .collect();
    FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        value_ids,
        function_ids,
    }
}

/// The most bindings, counting the blocks nested in them, that the evaluated
/// body of a lambda may have for an application to run a copy of it.
const APPLY_BUDGET: usize = 100;

/// The most bindings that the copies of lambda bodies may add to one body of a
/// function or entrypoint.
const APPLY_FUEL: usize = 10_000;

fn fits(block: &FlatBlock, budget: &mut usize) -> bool {
    block.bindings.iter().all(|binding| {
        let Some(rest) = budget.checked_sub(1) else {
            return false;
        };
        *budget = rest;
        match &binding.op {
            FlatOp::Match(match_) => match_.arms.iter().all(|arm| fits(&arm.body, budget)),
            FlatOp::HtmlFor(for_) => fits(&for_.body, budget),
            FlatOp::ArrayLoop(loop_) => fits(&loop_.body, budget),
            FlatOp::ArrayFold(fold) => fits(&fold.body, budget),
            FlatOp::OptionMap(map) => fits(&map.body, budget),
            _ => true,
        }
    })
}

/// What a binding of a value folded to.
enum Folded {
    /// An op, bound to the name as before.
    Op(IrDataOp),
    /// Another name, which the readers of the binding read instead.
    Name(ValueId),
}

struct Evaluator<'a> {
    value_ids: &'a mut ValueIdCounter,
    /// The ops of data of the bindings kept so far, for their readers to
    /// look at. Names are unique, so one map serves every nested block.
    values: HashMap<ValueId, IrDataOp>,
    /// The Html concats seen so far, which are bound only where a reader
    /// other than a concat reads them.
    html_concats: HashMap<ValueId, HtmlConcat>,
    /// The names that turned out to be another name: the bindings that
    /// folded to one, and the names the patterns of selected arms bind, each
    /// with the constructor operand it stands for.
    renames: HashMap<ValueId, ValueId>,
    lambdas: &'a [FlatLambda],
    /// The closures bound so far whose lambda has a body that fits
    /// `APPLY_BUDGET`, each with the bindings the body has, its lambda and
    /// the names it captures, for the applications that read them to copy.
    closures: HashMap<ValueId, (usize, &'a FlatLambda, Vec<ValueId>)>,
    /// The bindings the copies of lambda bodies may still add to the body
    /// being evaluated. Once it runs out, applications are kept.
    fuel: usize,
    modifier: IrModifier,
}

struct HtmlConcat {
    parts: Vec<ValueId>,
    bound: bool,
}

impl<'a> Evaluator<'a> {
    fn new(
        value_ids: &'a mut ValueIdCounter,
        lambdas: &'a [FlatLambda],
        modifier: IrModifier,
    ) -> Self {
        Evaluator {
            value_ids,
            lambdas,
            modifier,
            values: HashMap::new(),
            html_concats: HashMap::new(),
            renames: HashMap::new(),
            closures: HashMap::new(),
            fuel: APPLY_FUEL,
        }
    }

    fn resolve(&self, name: ValueId) -> ValueId {
        self.renames.get(&name).copied().unwrap_or(name)
    }

    fn bind_concat(&mut self, name: ValueId, out: &mut Vec<FlatBinding>) -> ValueId {
        let Some(concat) = self.html_concats.get_mut(&name) else {
            return name;
        };
        // Nothing binds the name of the concat where it stands, so the first
        // reader binds it, and each later reader, in another arm, binds a
        // fresh one.
        let var = if std::mem::replace(&mut concat.bound, true) {
            self.value_ids.next()
        } else {
            name
        };
        out.push(IrBinding {
            binder: IrBinder {
                var,
                typ: FlatType::HTML,
            },
            op: FlatOp::HtmlConcat(concat.parts.clone()),
        });
        var
    }

    fn block(&mut self, block: FlatBlock) -> FlatBlock {
        let mut bindings = Vec::with_capacity(block.bindings.len());
        self.bindings(block.bindings, &mut bindings);
        let result = self.resolve(block.result);
        let result = self.bind_concat(result, &mut bindings);
        IrBlock { bindings, result }
    }

    /// Whether the value of `name` surely matches the pattern, surely does
    /// not, or None when the ops of the bindings kept so far do not tell.
    /// On a sure match, each binding of the pattern is pushed to `bound`
    /// with the name of the part it binds.
    fn match_known(
        &self,
        pattern: &FlatPattern,
        name: ValueId,
        bound: &mut Vec<(ValueId, ValueId)>,
    ) -> Option<bool> {
        let (constructor, args, fields) = match pattern {
            Pattern::Wildcard => return Some(true),
            Pattern::Binding(binder) => {
                bound.push((binder.var, name));
                return Some(true);
            }
            Pattern::Constructor {
                constructor,
                args,
                fields,
            } => (constructor, args, fields),
        };
        let field_parts = |operands: &[(FieldName, ValueId)]| {
            fields
                .iter()
                .map(|field| {
                    let (_, operand) = operands
                        .iter()
                        .find(|(name, _)| *name == field.name)
                        .unwrap_or_else(|| panic!("no field {}", field.name.as_str()));
                    (&field.pattern, *operand)
                })
                .collect::<Vec<_>>()
        };
        let parts = match (constructor, self.values.get(&name)?) {
            (Constructor::BoolTrue, IrDataOp::BoolLiteral(value)) => return Some(*value),
            (Constructor::BoolFalse, IrDataOp::BoolLiteral(value)) => return Some(!*value),
            (Constructor::OptionSome, IrDataOp::OptionSome(inner)) => vec![(&args[0], *inner)],
            (Constructor::OptionSome, IrDataOp::OptionNone) => return Some(false),
            (Constructor::OptionNone, IrDataOp::OptionSome(_)) => return Some(false),
            (Constructor::OptionNone, IrDataOp::OptionNone) => return Some(true),
            (
                Constructor::EnumVariant { variant_name, .. },
                IrDataOp::Enum(op_variant, operands),
            ) => {
                if variant_name != op_variant {
                    return Some(false);
                }
                field_parts(operands)
            }
            (Constructor::Record { .. }, IrDataOp::Record(operands)) => field_parts(operands),
            (Constructor::Tuple, IrDataOp::Tuple(elements)) => {
                args.iter().zip(elements.iter().copied()).collect()
            }
            (Constructor::Literal(Literal::Int(literal)), IrDataOp::IntLiteral(value)) => {
                return Some(literal == value);
            }
            (Constructor::Literal(Literal::String(literal)), IrDataOp::StringLiteral(value)) => {
                return Some(literal == value);
            }
            _ => return None,
        };
        // A part that surely does not match settles it, whatever the
        // other parts do.
        let mut sure = Some(true);
        for (pattern, part) in parts {
            match self.match_known(pattern, part, bound) {
                Some(false) => return Some(false),
                None => sure = None,
                Some(true) => {}
            }
        }
        sure
    }

    /// The first arm the subject surely matches, with each binding of its
    /// pattern and the part it binds, unless an arm before it may match as
    /// well.
    fn selected_arm(&self, match_: &FlatMatch) -> Option<(usize, Vec<(ValueId, ValueId)>)> {
        for (index, arm) in match_.arms.iter().enumerate() {
            let mut bound = Vec::new();
            match self.match_known(&arm.pattern, match_.subject, &mut bound) {
                Some(true) => return Some((index, bound)),
                Some(false) => {}
                None => return None,
            }
        }
        None
    }

    /// Take the selected arm of a match, after letting the readers of the
    /// names its pattern binds read the parts they bind.
    fn take_arm(
        &mut self,
        match_: FlatMatch,
        index: usize,
        bound: Vec<(ValueId, ValueId)>,
    ) -> FlatBlock {
        self.renames.extend(bound);
        match_
            .arms
            .into_iter()
            .nth(index)
            .expect("the selected arm is one of the arms")
            .body
    }

    fn evaluate_arms(&mut self, match_: FlatMatch) -> FlatMatch {
        FlatMatch {
            subject: match_.subject,
            arms: match_
                .arms
                .into_iter()
                .map(|arm| FlatMatchArm {
                    pattern: arm.pattern,
                    body: self.block(arm.body),
                })
                .collect(),
        }
    }

    fn bindings(&mut self, bindings: Vec<FlatBinding>, out: &mut Vec<FlatBinding>) {
        for binding in bindings {
            self.binding(binding, out);
        }
    }

    fn binding(&mut self, binding: FlatBinding, out: &mut Vec<FlatBinding>) {
        let IrBinding { binder, mut op } = binding;
        let name = binder.var;
        op.for_each_operand_mut(&mut |operand| *operand = self.resolve(*operand));
        let mut op = match op {
            FlatOp::Match(match_) => {
                if let Some((index, bound)) = self.selected_arm(&match_) {
                    let arm = self.take_arm(match_, index, bound);
                    self.bindings(arm.bindings, out);
                    let result = self.resolve(arm.result);
                    self.renames.insert(name, result);
                    return;
                }
                FlatOp::Match(self.evaluate_arms(match_))
            }
            FlatOp::Data(op) => match self.fold(op, out) {
                Folded::Name(target) => {
                    self.renames.insert(name, target);
                    return;
                }
                Folded::Op(op) => {
                    self.values.insert(name, op.clone());
                    FlatOp::Data(op)
                }
            },
            FlatOp::HtmlFor(FlatFor {
                var,
                array,
                key,
                body,
            }) => FlatOp::HtmlFor(FlatFor {
                var,
                array,
                key,
                body: self.block(body),
            }),
            FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body,
            }) => FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body: self.block(body),
            }),
            FlatOp::ArrayFold(FlatArrayFold {
                acc,
                var,
                array,
                init,
                body,
            }) => FlatOp::ArrayFold(FlatArrayFold {
                acc,
                var,
                array,
                init,
                body: self.block(body),
            }),
            FlatOp::OptionMap(FlatOptionMap {
                kind,
                var,
                option,
                body,
            }) => match self.values.get(&option).cloned() {
                Some(IrDataOp::OptionNone) => {
                    self.values.insert(name, IrDataOp::OptionNone);
                    FlatOp::Data(IrDataOp::OptionNone)
                }
                Some(IrDataOp::OptionSome(inner)) => {
                    self.renames.insert(var.var, inner);
                    self.bindings(body.bindings, out);
                    let result = self.resolve(body.result);
                    match kind {
                        OptionMapKind::Map => {
                            let op = IrDataOp::OptionSome(result);
                            self.values.insert(name, op.clone());
                            FlatOp::Data(op)
                        }
                        OptionMapKind::AndThen => {
                            self.renames.insert(name, result);
                            return;
                        }
                    }
                }
                _ => FlatOp::OptionMap(FlatOptionMap {
                    kind,
                    var,
                    option,
                    body: self.block(body),
                }),
            },
            FlatOp::Lambda(id, captures) => {
                let lambdas = self.lambdas;
                let lambda = lambdas.iter().find(|lambda| lambda.id == id).unwrap();
                let mut budget = APPLY_BUDGET;
                if (self.modifier == IrModifier::State || lambda.modifier != IrModifier::State)
                    && fits(&lambda.body, &mut budget)
                {
                    self.closures
                        .insert(name, (APPLY_BUDGET - budget, lambda, captures.clone()));
                }
                FlatOp::Lambda(id, captures)
            }
            FlatOp::Apply(closure, args) => {
                if let Some((size, lambda, captures)) = self.closures.get(&closure)
                    && let Some(fuel) = self.fuel.checked_sub(*size)
                {
                    self.fuel = fuel;
                    let arguments = lambda
                        .captures
                        .iter()
                        .zip(captures)
                        .chain(lambda.parameters.iter().zip(&args))
                        .map(|(binder, name)| (binder.var, *name))
                        .collect();
                    let body =
                        Freshener::new(&mut *self.value_ids, arguments).freshen_block(&lambda.body);
                    self.bindings(body.bindings, out);
                    let result = self.resolve(body.result);
                    self.renames.insert(name, result);
                    return;
                }
                FlatOp::Apply(closure, args)
            }
            FlatOp::HtmlConcat(parts) => {
                let mut flattened = Vec::with_capacity(parts.len());
                for part in parts {
                    match self.html_concats.get(&part) {
                        Some(concat) => flattened.extend(concat.parts.iter().copied()),
                        None => flattened.push(part),
                    }
                }
                if flattened.len() == 1 {
                    self.renames.insert(name, flattened[0]);
                } else {
                    let concat = HtmlConcat {
                        parts: flattened,
                        bound: false,
                    };
                    self.html_concats.insert(name, concat);
                }
                return;
            }
            FlatOp::HtmlEscape(string) => match self.values.get(&string) {
                Some(IrDataOp::StringLiteral(value)) => FlatOp::HtmlText(value.clone()),
                _ => FlatOp::HtmlEscape(string),
            },
            FlatOp::HtmlElement(mut element) => {
                let values = &self.values;
                element.attributes.retain(|(_, attribute)| {
                    !matches!(attribute, FlatAttribute::Presence(present)
                        if matches!(values.get(present), Some(IrDataOp::BoolLiteral(false))))
                });
                for (_, attribute) in &mut element.attributes {
                    let constant = match attribute {
                        FlatAttribute::Value(value) => match values.get(value) {
                            Some(IrDataOp::StringLiteral(value)) => Some(Some(value.clone())),
                            _ => None,
                        },
                        FlatAttribute::Presence(present) => match values.get(present) {
                            Some(IrDataOp::BoolLiteral(true)) => Some(None),
                            _ => None,
                        },
                        FlatAttribute::Constant(_) => None,
                    };
                    if let Some(constant) = constant {
                        *attribute = FlatAttribute::Constant(constant);
                    }
                }
                FlatOp::HtmlElement(element)
            }
            // A state is never constant, as a click may have set it.
            op @ (FlatOp::State(_)
            | FlatOp::Call(..)
            | FlatOp::Island(..)
            | FlatOp::AssertEq(..)
            | FlatOp::Interval(..)
            | FlatOp::KeydownListener(_)
            | FlatOp::HtmlText(_)
            | FlatOp::HtmlSlot(_)
            | FlatOp::HtmlSeparator) => op,
        };
        // Only Html reads a concat, so this binds none for a value.
        op.for_each_operand_mut(&mut |operand| *operand = self.bind_concat(*operand, out));
        out.push(IrBinding { binder, op });
    }

    /// Fold an op whose operands are resolved. Returns the constant or
    /// name it computes when the operands allow it, and the op unchanged
    /// otherwise.
    fn fold(&mut self, op: IrDataOp, out: &mut Vec<FlatBinding>) -> Folded {
        match op {
            IrDataOp::FieldAccess(record, field) => match self.values.get(&record) {
                Some(IrDataOp::Record(fields)) => Folded::Name(
                    fields
                        .iter()
                        .find(|(name, _)| *name == field)
                        .map(|(_, value)| *value)
                        .unwrap_or_else(|| panic!("record has no field {}", field.as_str())),
                ),
                _ => Folded::Op(IrDataOp::FieldAccess(record, field)),
            },
            IrDataOp::TupleIndex(tuple, index) => match self.values.get(&tuple) {
                Some(IrDataOp::Tuple(elements)) => Folded::Name(elements[index]),
                _ => Folded::Op(IrDataOp::TupleIndex(tuple, index)),
            },
            IrDataOp::StringConcat(parts) => {
                let mut flattened = Vec::with_capacity(parts.len());
                for part in parts {
                    match self.values.get(&part) {
                        Some(IrDataOp::StringConcat(subparts)) => {
                            flattened.extend(subparts.iter().copied());
                        }
                        _ => flattened.push(part),
                    }
                }
                let mut merged: Vec<ValueId> = Vec::with_capacity(flattened.len());
                for part in flattened {
                    let literal = match self.values.get(&part) {
                        Some(IrDataOp::StringLiteral(value)) => Some(value.clone()),
                        _ => None,
                    };
                    let Some(value) = literal else {
                        merged.push(part);
                        continue;
                    };
                    if value.as_str().is_empty() {
                        continue;
                    }
                    let previous = merged.last().and_then(|last| match self.values.get(last) {
                        Some(IrDataOp::StringLiteral(value)) => Some(value.clone()),
                        _ => None,
                    });
                    match previous {
                        // Two constants in a row become one new constant,
                        // bound just before the concat.
                        Some(previous) => {
                            let mut combined = String::with_capacity(
                                previous.as_str().len() + value.as_str().len(),
                            );
                            combined.push_str(previous.as_str());
                            combined.push_str(value.as_str());
                            let name = self.value_ids.next();
                            let op = IrDataOp::StringLiteral(CheapString::new(combined));
                            self.values.insert(name, op.clone());
                            out.push(IrBinding {
                                binder: IrBinder {
                                    var: name,
                                    typ: FlatType::STRING,
                                },
                                op: FlatOp::Data(op),
                            });
                            *merged.last_mut().expect("a previous part exists") = name;
                        }
                        None => merged.push(part),
                    }
                }
                match merged.len() {
                    0 => Folded::Op(IrDataOp::StringLiteral(CheapString::new(String::new()))),
                    1 => Folded::Name(merged[0]),
                    _ => Folded::Op(IrDataOp::StringConcat(merged)),
                }
            }
            data => {
                let folded = match &data {
                    IrDataOp::NumericAdd(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::IntLiteral(l.wrapping_add(*r)))
                            }
                            (Some(IrDataOp::FloatLiteral(l)), Some(IrDataOp::FloatLiteral(r))) => {
                                Some(IrDataOp::FloatLiteral(l + r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::NumericSubtract(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::IntLiteral(l.wrapping_sub(*r)))
                            }
                            (Some(IrDataOp::FloatLiteral(l)), Some(IrDataOp::FloatLiteral(r))) => {
                                Some(IrDataOp::FloatLiteral(l - r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::NumericMultiply(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::IntLiteral(l.wrapping_mul(*r)))
                            }
                            (Some(IrDataOp::FloatLiteral(l)), Some(IrDataOp::FloatLiteral(r))) => {
                                Some(IrDataOp::FloatLiteral(l * r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::NumericDivide(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::IntLiteral(match *r {
                                    0 => 0,
                                    _ => match l.wrapping_rem(*r) {
                                        m if m != 0 && (m < 0) != (*r < 0) => {
                                            l.wrapping_div(*r) - 1
                                        }
                                        _ => l.wrapping_div(*r),
                                    },
                                }))
                            }
                            (Some(IrDataOp::FloatLiteral(l)), Some(IrDataOp::FloatLiteral(r))) => {
                                Some(IrDataOp::FloatLiteral(l / r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::IntRemainder(left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::IntLiteral(match *r {
                                    0 => *l,
                                    _ => match l.wrapping_rem(*r) {
                                        m if m != 0 && (m < 0) != (*r < 0) => m + r,
                                        m => m,
                                    },
                                }))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::Equals(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::BoolLiteral(l)), Some(IrDataOp::BoolLiteral(r))) => {
                                Some(IrDataOp::BoolLiteral(l == r))
                            }
                            (
                                Some(IrDataOp::StringLiteral(l)),
                                Some(IrDataOp::StringLiteral(r)),
                            ) => Some(IrDataOp::BoolLiteral(l.as_str() == r.as_str())),
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::BoolLiteral(l == r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::LessThan(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::BoolLiteral(l < r))
                            }
                            (Some(IrDataOp::FloatLiteral(l)), Some(IrDataOp::FloatLiteral(r))) => {
                                Some(IrDataOp::BoolLiteral(l < r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::LessThanOrEqual(_, left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::IntLiteral(l)), Some(IrDataOp::IntLiteral(r))) => {
                                Some(IrDataOp::BoolLiteral(l <= r))
                            }
                            (Some(IrDataOp::FloatLiteral(l)), Some(IrDataOp::FloatLiteral(r))) => {
                                Some(IrDataOp::BoolLiteral(l <= r))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::NumericNegation(_, operand) => match self.values.get(operand) {
                        Some(IrDataOp::IntLiteral(value)) => {
                            Some(IrDataOp::IntLiteral(value.wrapping_neg()))
                        }
                        Some(IrDataOp::FloatLiteral(value)) => Some(IrDataOp::FloatLiteral(-value)),
                        _ => None,
                    },
                    IrDataOp::BoolNegation(operand) => match self.values.get(operand) {
                        Some(IrDataOp::BoolLiteral(value)) => Some(IrDataOp::BoolLiteral(!value)),
                        _ => None,
                    },
                    IrDataOp::IntToString(operand) => match self.values.get(operand) {
                        Some(IrDataOp::IntLiteral(value)) => {
                            Some(IrDataOp::StringLiteral(CheapString::new(value.to_string())))
                        }
                        _ => None,
                    },
                    IrDataOp::UrlFilter(operand) => match self.values.get(operand) {
                        Some(IrDataOp::StringLiteral(value)) => {
                            Some(IrDataOp::StringLiteral(match url_filter(value.as_str()) {
                                BLOCKED_URL => CheapString::new(BLOCKED_URL.to_string()),
                                _ => value.clone(),
                            }))
                        }
                        _ => None,
                    },
                    IrDataOp::StringEncodeUriComponent(operand) => match self.values.get(operand) {
                        Some(IrDataOp::StringLiteral(value)) => Some(IrDataOp::StringLiteral(
                            CheapString::new(encode_uri_component(value.as_str())),
                        )),
                        _ => None,
                    },
                    IrDataOp::FloatToInt(operand) => match self.values.get(operand) {
                        Some(IrDataOp::FloatLiteral(value)) => {
                            Some(IrDataOp::IntLiteral(*value as i32))
                        }
                        _ => None,
                    },
                    IrDataOp::IntToFloat(operand) => match self.values.get(operand) {
                        Some(IrDataOp::IntLiteral(value)) => {
                            Some(IrDataOp::FloatLiteral(*value as f64))
                        }
                        _ => None,
                    },
                    IrDataOp::StringLength(operand) => match self.values.get(operand) {
                        Some(IrDataOp::StringLiteral(value)) => {
                            Some(IrDataOp::IntLiteral(value.as_str().chars().count() as i32))
                        }
                        _ => None,
                    },
                    IrDataOp::StringSlice(string, start, end) => match (
                        self.values.get(string),
                        self.values.get(start),
                        self.values.get(end),
                    ) {
                        (
                            Some(IrDataOp::StringLiteral(string)),
                            Some(IrDataOp::IntLiteral(start)),
                            Some(IrDataOp::IntLiteral(end)),
                        ) => Some(IrDataOp::StringLiteral(CheapString::new(
                            string_slice(string.as_str(), *start, *end).to_string(),
                        ))),
                        _ => None,
                    },
                    IrDataOp::StringContains(string, other) => {
                        match (self.values.get(string), self.values.get(other)) {
                            (
                                Some(IrDataOp::StringLiteral(string)),
                                Some(IrDataOp::StringLiteral(other)),
                            ) => Some(IrDataOp::BoolLiteral(
                                string.as_str().contains(other.as_str()),
                            )),
                            _ => None,
                        }
                    }
                    IrDataOp::StringStartsWith(string, other) => {
                        match (self.values.get(string), self.values.get(other)) {
                            (
                                Some(IrDataOp::StringLiteral(string)),
                                Some(IrDataOp::StringLiteral(other)),
                            ) => Some(IrDataOp::BoolLiteral(
                                string.as_str().starts_with(other.as_str()),
                            )),
                            _ => None,
                        }
                    }
                    IrDataOp::StringEndsWith(string, other) => {
                        match (self.values.get(string), self.values.get(other)) {
                            (
                                Some(IrDataOp::StringLiteral(string)),
                                Some(IrDataOp::StringLiteral(other)),
                            ) => Some(IrDataOp::BoolLiteral(
                                string.as_str().ends_with(other.as_str()),
                            )),
                            _ => None,
                        }
                    }
                    IrDataOp::ArrayIsEmpty(operand) => match self.values.get(operand) {
                        Some(IrDataOp::Array(elements)) => {
                            Some(IrDataOp::BoolLiteral(elements.is_empty()))
                        }
                        _ => None,
                    },
                    IrDataOp::ArrayLength(operand) => match self.values.get(operand) {
                        Some(IrDataOp::Array(elements)) => {
                            Some(IrDataOp::IntLiteral(elements.len() as i32))
                        }
                        _ => None,
                    },
                    IrDataOp::ArrayGet(array, index) => {
                        match (self.values.get(array), self.values.get(index)) {
                            (
                                Some(IrDataOp::Array(elements)),
                                Some(IrDataOp::IntLiteral(index)),
                            ) => Some(
                                match usize::try_from(*index)
                                    .ok()
                                    .and_then(|index| elements.get(index))
                                {
                                    Some(element) => IrDataOp::OptionSome(*element),
                                    None => IrDataOp::OptionNone,
                                },
                            ),
                            _ => None,
                        }
                    }
                    IrDataOp::ArrayConcat(left, right) => {
                        match (self.values.get(left), self.values.get(right)) {
                            (Some(IrDataOp::Array(left)), Some(IrDataOp::Array(right))) => {
                                Some(IrDataOp::Array(left.iter().chain(right).copied().collect()))
                            }
                            _ => None,
                        }
                    }
                    IrDataOp::ArraySlice(array, start, end) => match (
                        self.values.get(array),
                        self.values.get(start),
                        self.values.get(end),
                    ) {
                        (
                            Some(IrDataOp::Array(elements)),
                            Some(IrDataOp::IntLiteral(start)),
                            Some(IrDataOp::IntLiteral(end)),
                        ) => {
                            let start = ((*start).max(0) as usize).min(elements.len());
                            let end = ((*end).max(0) as usize).clamp(start, elements.len());
                            Some(IrDataOp::Array(elements[start..end].to_vec()))
                        }
                        _ => None,
                    },
                    _ => None,
                };
                Folded::Op(folded.unwrap_or(data))
            }
        }
    }
}

#[cfg(test)]
mod tests {

    use super::*;

    use crate::hop::typing::{NumericType, Ty};
    use crate::ir::flat_program::FlatProgram;
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_program_generator::{random_entrypoint_args, random_program};
    use crate::ir::flat_type::FlatType;
    use crate::ir::flat_type_declarations_builder::FlatTypeDeclarationsBuilder;
    use crate::ir::flat_typecheck;
    use crate::ir::runtime::eval_error::EvalError;
    use crate::ir::runtime::flat_evaluator::{Limits, evaluate_entrypoint};
    use crate::session::Session;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    #[test]
    fn fuzz_random_programs_evaluate_identically_after_partial_evaluation() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            let entrypoint_args = random_entrypoint_args(&program, u)?;

            let before_program = program.clone();
            let before: Vec<Result<String, EvalError>> = entrypoint_args
                .iter()
                .map(|(entrypoint, args)| {
                    evaluate_entrypoint(&program, *entrypoint, args.clone(), Limits::FUZZ)
                })
                .collect();

            let program = perform_partial_evaluation(program);
            flat_typecheck::typecheck(&program).unwrap();

            // The pass drops no computation but a selected arm's siblings,
            // which never ran, so the output stays the same.
            for ((entrypoint, args), before) in entrypoint_args.iter().zip(before) {
                let after = evaluate_entrypoint(&program, *entrypoint, args.clone(), Limits::FUZZ);
                match (before, after) {
                    (Ok(before), Ok(after)) => assert_eq!(
                        before, after,
                        "entrypoint {entrypoint}\n-- before --\n{before_program}\n-- after --\n{program}"
                    ),
                    (Err(EvalError::HtmlSize { .. }), Err(EvalError::HtmlSize { .. }))
                    | (Err(EvalError::StringLength { .. }), Err(EvalError::StringLength { .. }))
                    | (Err(EvalError::ArrayLength { .. }), Err(EvalError::ArrayLength { .. })) => {}
                    // The pass evaluates ops ahead of time, so the program may
                    // stay under the op count limit after it.
                    (Err(EvalError::OpCount { .. }), _) => {}
                    // The pass runs the body of a lambda in place of its
                    // application, which opens no frame, so the program may
                    // stay under the call depth limit after it.
                    (Err(EvalError::CallDepth { .. }), _) => {}
                    (before, after) => panic!(
                        "entrypoint {entrypoint}: before {before:?}, after {after:?}\n-- before --\n{before_program}\n-- after --\n{program}"
                    ),
                }
            }
            Ok(())
        });
    }

    fn check(program: FlatProgram, expected: Expect) {
        let before = program.to_string();
        let after = perform_partial_evaluation(program).to_string();
        expected.assert_eq(&format!("-- before --\n{before}\n-- after --\n{after}"));
    }

    /// Like `check`, on the Flat IR the source compiles to.
    fn check_source(source: &str, expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let (flat, _) = session.compile_flat(None, None);
        check(flat, expected);
    }

    #[test]
    fn should_keep_an_application_of_a_lambda_with_state_in_a_body_without_state() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Plain", [], |t| {
                    let counter = t.state_lambda([], |t, _| {
                        t.escape(t.int_to_string(t.tuple_index(t.state(t.int(0)), 0)))
                    });
                    t.apply(counter, [])
                })
                .state_entrypoint("Stateful", [], |t| {
                    let counter = t.state_lambda([], |t, _| {
                        t.escape(t.int_to_string(t.tuple_index(t.state(t.int(0)), 0)))
                    });
                    t.apply(counter, [])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                state lambda l0[]() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  v4
                }
                state lambda l1[]() -> Html {
                  let v7: Int = 0
                  let v8: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v7)
                  let v9: Int = tuple_index(v8, 0)
                  let v10: String = int_to_string(v9)
                  let v11: Html = escape(v10)
                  v11
                }
                entrypoint Plain@e0() -> Html {
                  let v5: StateFn[Html] = l0[]
                  let v6: Html = v5()
                  v6
                }
                state entrypoint Stateful@e1() -> Html {
                  let v12: StateFn[Html] = l1[]
                  let v13: Html = v12()
                  v13
                }

                -- after --
                state lambda l0[]() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  v4
                }
                state lambda l1[]() -> Html {
                  let v7: Int = 0
                  let v8: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v7)
                  let v9: Int = tuple_index(v8, 0)
                  let v10: String = int_to_string(v9)
                  let v11: Html = escape(v10)
                  v11
                }
                entrypoint Plain@e0() -> Html {
                  let v5: StateFn[Html] = l0[]
                  let v6: Html = v5()
                  v6
                }
                state entrypoint Stateful@e1() -> Html {
                  let v12: StateFn[Html] = l1[]
                  let v14: Int = 0
                  let v15: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v14)
                  let v16: Int = tuple_index(v15, 0)
                  let v17: String = int_to_string(v16)
                  let v18: Html = escape(v17)
                  v18
                }
            "#]],
        );
    }

    #[test]
    fn should_run_a_copy_of_a_lambda_in_place_of_each_application() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    let ten = t.int(10);
                    let add = t.lambda([FlatType::INT], |t, params| {
                        t.add(NumericType::Int, params[0], ten)
                    });
                    let known = t.apply(add, [t.int(1)]);
                    let unknown = t.apply(add, [t.param("n")]);
                    t.html_concat([
                        t.escape(t.int_to_string(known)),
                        t.escape(t.int_to_string(unknown)),
                    ])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                lambda l0[
                  v4: Int,
                ](
                  v2: Int,
                ) -> Int {
                  let v3: Int = int_add(v2, v4)
                  v3
                }
                entrypoint Test@e0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 10
                  let v5: Fn[Int, Int] = l0[v1]
                  let v6: Int = 1
                  let v7: Int = v5(v6)
                  let v8: Int = v5(v0)
                  let v9: String = int_to_string(v7)
                  let v10: Html = escape(v9)
                  let v11: String = int_to_string(v8)
                  let v12: Html = escape(v11)
                  let v13: Html = concat(v10, v12)
                  v13
                }

                -- after --
                lambda l0[
                  v4: Int,
                ](
                  v2: Int,
                ) -> Int {
                  let v3: Int = int_add(v2, v4)
                  v3
                }
                entrypoint Test@e0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 10
                  let v5: Fn[Int, Int] = l0[v1]
                  let v6: Int = 1
                  let v14: Int = 11
                  let v15: Int = int_add(v0, v1)
                  let v9: String = "11"
                  let v10: Html = text("11")
                  let v11: String = int_to_string(v15)
                  let v12: Html = escape(v11)
                  let v13: Html = concat(v10, v12)
                  v13
                }
            "#]],
        );
    }

    #[test]
    fn should_select_an_arm_a_partly_known_subject_surely_matches() {
        check_source(
            indoc! {r#"
                page Test(nickname: Option[String]) {
                  fn body() -> Html {
                    match (true, nickname) {
                      (false, _) => <p>guest</p>,
                      (true, name) => <p>{name.unwrap_or("member")}</p>,
                    }
                  }
                }
            "#},
            expect![[r#"
                -- before --
                fn unwrap_or@f0(
                  self@v13: Option[String],
                  fallback@v14: String,
                ) -> String {
                  let v16: String = match v13 {
                    Some(v15: String) => {
                      v15
                    }
                    None => {
                      v14
                    }
                  }
                  v16
                }
                entrypoint body@e0(
                  nickname@v0: Option[String],
                ) -> Html {
                  let v1: Bool = true
                  let v2: Tuple[Bool, Option[String]] = (v1, v0)
                  let v12: Html = match v2 {
                    (false, _) => {
                      let v3: Html = text("guest")
                      let v4: Html = concat(v3)
                      let v5: Html = element("p", {}, v4)
                      v5
                    }
                    (true, v6: Option[String]) => {
                      let v7: String = "member"
                      let v8: String = f0(v6, v7)
                      let v9: Html = escape(v8)
                      let v10: Html = concat(v9)
                      let v11: Html = element("p", {}, v10)
                      v11
                    }
                  }
                  v12
                }

                -- after --
                fn unwrap_or@f0(
                  self@v13: Option[String],
                  fallback@v14: String,
                ) -> String {
                  let v16: String = match v13 {
                    Some(v15: String) => {
                      v15
                    }
                    None => {
                      v14
                    }
                  }
                  v16
                }
                entrypoint body@e0(
                  nickname@v0: Option[String],
                ) -> Html {
                  let v1: Bool = true
                  let v2: Tuple[Bool, Option[String]] = (v1, v0)
                  let v7: String = "member"
                  let v8: String = f0(v0, v7)
                  let v9: Html = escape(v8)
                  let v11: Html = element("p", {}, v9)
                  v11
                }
            "#]],
        );
    }

    #[test]
    fn should_keep_a_match_when_an_arm_before_the_one_that_matches_may_match() {
        check_source(
            indoc! {r#"
                page Test(nickname: Option[String]) {
                  fn body() -> Html {
                    match (true, nickname) {
                      (true, Some(name)) => <p>{name}</p>,
                      (_, _) => <p>member</p>,
                    }
                  }
                }
            "#},
            expect![[r#"
                -- before --
                entrypoint body@e0(
                  nickname@v0: Option[String],
                ) -> Html {
                  let v1: Bool = true
                  let v2: Tuple[Bool, Option[String]] = (v1, v0)
                  let v10: Html = match v2 {
                    (true, Some(v3: String)) => {
                      let v4: Html = escape(v3)
                      let v5: Html = concat(v4)
                      let v6: Html = element("p", {}, v5)
                      v6
                    }
                    (_, _) => {
                      let v7: Html = text("member")
                      let v8: Html = concat(v7)
                      let v9: Html = element("p", {}, v8)
                      v9
                    }
                  }
                  v10
                }

                -- after --
                entrypoint body@e0(
                  nickname@v0: Option[String],
                ) -> Html {
                  let v1: Bool = true
                  let v2: Tuple[Bool, Option[String]] = (v1, v0)
                  let v10: Html = match v2 {
                    (true, Some(v3: String)) => {
                      let v4: Html = escape(v3)
                      let v6: Html = element("p", {}, v4)
                      v6
                    }
                    (_, _) => {
                      let v7: Html = text("member")
                      let v9: Html = element("p", {}, v7)
                      v9
                    }
                  }
                  v10
                }
            "#]],
        );
    }

    #[test]
    fn should_fold_arithmetic_with_wrapping() {
        check(
            FlatProgramBuilder::new()
                .function("wrap", [], Ty::Int, |t| {
                    t.add(NumericType::Int, t.int(i32::MAX), t.int(1))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn wrap@f0() -> Int {
                  let v0: Int = 2147483647
                  let v1: Int = 1
                  let v2: Int = int_add(v0, v1)
                  v2
                }

                -- after --
                fn wrap@f0() -> Int {
                  let v0: Int = 2147483647
                  let v1: Int = 1
                  let v2: Int = -2147483648
                  v2
                }
            "#]],
        );
    }

    #[test]
    fn should_select_the_arm_of_a_match_on_a_negated_constant() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.match_(t.not(t.bool(true)), |m| {
                        m.arm(Pat::True, |t, _| t.text("yes"));
                        m.arm(Pat::False, |t, _| t.text("no"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Bool = true
                  let v1: Bool = bool_not(v0)
                  let v4: Html = match v1 {
                    true => {
                      let v2: Html = text("yes")
                      v2
                    }
                    false => {
                      let v3: Html = text("no")
                      v3
                    }
                  }
                  v4
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: Bool = true
                  let v1: Bool = false
                  let v3: Html = text("no")
                  v3
                }
            "#]],
        );
    }

    #[test]
    fn should_keep_a_match_on_a_dynamic_subject() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("flag", Ty::Bool)], |t| {
                    t.match_(t.param("flag"), |m| {
                        m.arm(Pat::True, |t, _| t.text("yes"));
                        m.arm(Pat::False, |t, _| t.text("no"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  flag@v0: Bool,
                ) -> Html {
                  let v3: Html = match v0 {
                    true => {
                      let v1: Html = text("yes")
                      v1
                    }
                    false => {
                      let v2: Html = text("no")
                      v2
                    }
                  }
                  v3
                }

                -- after --
                entrypoint Test@e0(
                  flag@v0: Bool,
                ) -> Html {
                  let v3: Html = match v0 {
                    true => {
                      let v1: Html = text("yes")
                      v1
                    }
                    false => {
                      let v2: Html = text("no")
                      v2
                    }
                  }
                  v3
                }
            "#]],
        );
    }

    #[test]
    fn should_filter_a_known_url_ahead_of_time() {
        check_source(
            indoc! {r#"
                page Test(u: String) {
                  fn body() -> Html {
                    <>
                      <a href="javascript:alert(1)">A</a>
                      <a href="/b">B</a>
                      <a href={u}>C</a>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- before --
                entrypoint body@e0(
                  u@v0: String,
                ) -> Html {
                  let v1: String = "javascript:alert(1)"
                  let v2: String = url_filter(v1)
                  let v3: Html = text("A")
                  let v4: Html = concat(v3)
                  let v5: Html = element("a", {href: v2}, v4)
                  let v6: String = "/b"
                  let v7: String = url_filter(v6)
                  let v8: Html = text("B")
                  let v9: Html = concat(v8)
                  let v10: Html = element("a", {href: v7}, v9)
                  let v11: String = url_filter(v0)
                  let v12: Html = text("C")
                  let v13: Html = concat(v12)
                  let v14: Html = element("a", {href: v11}, v13)
                  let v15: Html = concat(v5, v10, v14)
                  v15
                }

                -- after --
                entrypoint body@e0(
                  u@v0: String,
                ) -> Html {
                  let v1: String = "javascript:alert(1)"
                  let v2: String = "about:invalid#unsafe-url"
                  let v3: Html = text("A")
                  let v5: Html = element("a", {href: "about:invalid#unsafe-url"}, v3)
                  let v6: String = "/b"
                  let v7: String = "/b"
                  let v8: Html = text("B")
                  let v10: Html = element("a", {href: "/b"}, v8)
                  let v11: String = url_filter(v0)
                  let v12: Html = text("C")
                  let v14: Html = element("a", {href: v11}, v12)
                  let v15: Html = concat(v5, v10, v14)
                  v15
                }
            "#]],
        );
    }

    #[test]
    fn should_read_a_field_of_a_record_constructor() {
        let types = FlatTypeDeclarationsBuilder::new()
            .record("Point", [("x", Ty::Int), ("y", Ty::Int)])
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    t.escape(t.int_to_string(t.field_access(
                        t.record(
                            t.ty(Ty::named("Point")),
                            [("x", t.param("n")), ("y", t.int(2))],
                        ),
                        "x",
                    )))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 2
                  let v2: Point = {x: v0, y: v1}
                  let v3: Int = v2.x
                  let v4: String = int_to_string(v3)
                  let v5: Html = escape(v4)
                  v5
                }

                -- after --
                entrypoint Test@e0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 2
                  let v2: Point = {x: v0, y: v1}
                  let v4: String = int_to_string(v0)
                  let v5: Html = escape(v4)
                  v5
                }
            "#]],
        );
    }

    #[test]
    fn should_read_an_element_of_a_tuple_constructor() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("n", Ty::Int)], |t| {
                    let pair = t.tuple([t.int(2), t.param("n")]);
                    t.escape(t.int_to_string(t.tuple_index(pair, 1)))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 2
                  let v2: Tuple[Int, Int] = (v1, v0)
                  let v3: Int = tuple_index(v2, 1)
                  let v4: String = int_to_string(v3)
                  let v5: Html = escape(v4)
                  v5
                }

                -- after --
                entrypoint Test@e0(
                  n@v0: Int,
                ) -> Html {
                  let v1: Int = 2
                  let v2: Tuple[Int, Int] = (v1, v0)
                  let v4: String = int_to_string(v0)
                  let v5: Html = escape(v4)
                  v5
                }
            "#]],
        );
    }

    #[test]
    fn should_select_the_tuple_arm_and_bind_its_components() {
        check(
            FlatProgramBuilder::new()
                .function("second", [], Ty::String, |t| {
                    t.match_(t.tuple([t.int(1), t.str("two")]), |m| {
                        m.arm(
                            Pat::Tuple(vec![Pat::Wildcard, Pat::bind("second")]),
                            |_, arm| arm.binding("second"),
                        );
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn second@f0() -> String {
                  let v0: Int = 1
                  let v1: String = "two"
                  let v2: Tuple[Int, String] = (v0, v1)
                  let v4: String = match v2 {
                    (_, v3: String) => {
                      v3
                    }
                  }
                  v4
                }

                -- after --
                fn second@f0() -> String {
                  let v0: Int = 1
                  let v1: String = "two"
                  let v2: Tuple[Int, String] = (v0, v1)
                  v1
                }
            "#]],
        );
    }

    #[test]
    fn should_flatten_a_concat_and_merge_its_adjacent_constants() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("dyn", Ty::String)], |t| {
                    t.escape(t.string_concat([
                        t.string_concat(vec![t.param("dyn"), t.str("a")]),
                        t.string_concat(vec![t.str("b"), t.param("dyn")]),
                    ]))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  dyn@v0: String,
                ) -> Html {
                  let v1: String = "a"
                  let v2: String = string_concat(v0, v1)
                  let v3: String = "b"
                  let v4: String = string_concat(v3, v0)
                  let v5: String = string_concat(v2, v4)
                  let v6: Html = escape(v5)
                  v6
                }

                -- after --
                entrypoint Test@e0(
                  dyn@v0: String,
                ) -> Html {
                  let v1: String = "a"
                  let v2: String = string_concat(v0, v1)
                  let v3: String = "b"
                  let v4: String = string_concat(v3, v0)
                  let v7: String = "ab"
                  let v5: String = string_concat(v0, v7, v0)
                  let v6: Html = escape(v5)
                  v6
                }
            "#]],
        );
    }

    #[test]
    fn should_drop_empty_strings_and_read_the_one_part_left() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("dyn", Ty::String)], |t| {
                    t.escape(t.string_concat([t.str(""), t.param("dyn"), t.str("")]))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  dyn@v0: String,
                ) -> Html {
                  let v1: String = ""
                  let v2: String = ""
                  let v3: String = string_concat(v1, v0, v2)
                  let v4: Html = escape(v3)
                  v4
                }

                -- after --
                entrypoint Test@e0(
                  dyn@v0: String,
                ) -> Html {
                  let v1: String = ""
                  let v2: String = ""
                  let v4: Html = escape(v0)
                  v4
                }
            "#]],
        );
    }

    #[test]
    fn should_fold_a_concat_of_constants_to_one_constant() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.escape(t.string_concat([t.str("Hello, "), t.str("World")]))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "Hello, "
                  let v1: String = "World"
                  let v2: String = string_concat(v0, v1)
                  let v3: Html = escape(v2)
                  v3
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: String = "Hello, "
                  let v1: String = "World"
                  let v4: String = "Hello, World"
                  let v3: Html = text("Hello, World")
                  v3
                }
            "#]],
        );
    }

    #[test]
    fn should_flatten_a_nested_html_concat() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.html_concat([
                        t.text("a"),
                        t.html_concat(vec![t.text("b"), t.text("c")]),
                        t.html_concat(vec![t.text("d")]),
                    ])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("a")
                  let v1: Html = text("b")
                  let v2: Html = text("c")
                  let v3: Html = concat(v1, v2)
                  let v4: Html = text("d")
                  let v5: Html = concat(v4)
                  let v6: Html = concat(v0, v3, v5)
                  v6
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("a")
                  let v1: Html = text("b")
                  let v2: Html = text("c")
                  let v4: Html = text("d")
                  let v6: Html = concat(v0, v1, v2, v4)
                  v6
                }
            "#]],
        );
    }

    #[test]
    fn should_bind_an_html_concat_in_the_arm_that_reads_it_whole() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("flag", Ty::Bool)], |t| {
                    let inner = t.html_concat([t.text("a"), t.text("b")]);
                    t.match_(t.param("flag"), |m| {
                        m.arm(Pat::True, |t, _| t.html_concat([inner, t.text("c")]));
                        m.arm(Pat::False, |_, _| inner);
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  flag@v0: Bool,
                ) -> Html {
                  let v1: Html = text("a")
                  let v2: Html = text("b")
                  let v3: Html = concat(v1, v2)
                  let v6: Html = match v0 {
                    true => {
                      let v4: Html = text("c")
                      let v5: Html = concat(v3, v4)
                      v5
                    }
                    false => {
                      v3
                    }
                  }
                  v6
                }

                -- after --
                entrypoint Test@e0(
                  flag@v0: Bool,
                ) -> Html {
                  let v1: Html = text("a")
                  let v2: Html = text("b")
                  let v6: Html = match v0 {
                    true => {
                      let v4: Html = text("c")
                      let v5: Html = concat(v1, v2, v4)
                      v5
                    }
                    false => {
                      let v3: Html = concat(v1, v2)
                      v3
                    }
                  }
                  v6
                }
            "#]],
        );
    }

    #[test]
    fn should_select_an_enum_arm_and_bind_its_fields_to_the_constructor_operands() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Shape",
                [("Dot", vec![]), ("Circle", vec![("radius", Ty::Int)])],
            )
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .function("area", [("n", Ty::Int)], Ty::Int, |t| {
                    t.match_(
                        t.enum_variant_with_fields(
                            t.ty(Ty::named("Shape")),
                            "Circle",
                            [("radius", t.param("n"))],
                        ),
                        |m| {
                            m.arm(Pat::variant("Dot", []), |t, _| t.int(0));
                            m.arm(
                                Pat::variant("Circle", [("radius", Pat::bind("r"))]),
                                |t, arm| {
                                    t.mul(NumericType::Int, arm.binding("r"), arm.binding("r"))
                                },
                            );
                        },
                    )
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn area@f0(
                  n@v0: Int,
                ) -> Int {
                  let v1: Shape = Circle {radius: v0}
                  let v5: Int = match v1 {
                    Shape::Dot => {
                      let v2: Int = 0
                      v2
                    }
                    Shape::Circle {radius@v3: Int} => {
                      let v4: Int = int_mul(v3, v3)
                      v4
                    }
                  }
                  v5
                }

                -- after --
                fn area@f0(
                  n@v0: Int,
                ) -> Int {
                  let v1: Shape = Circle {radius: v0}
                  let v4: Int = int_mul(v0, v0)
                  v4
                }
            "#]],
        );
    }

    #[test]
    fn should_select_the_some_arm_and_bind_its_value() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.match_(t.some(t.str("x")), |m| {
                        m.arm(Pat::some(Pat::bind("v")), |t, arm| {
                            t.escape(arm.binding("v"))
                        });
                        m.arm(Pat::None, |t, _| t.text("none"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "x"
                  let v1: Option[String] = Some(v0)
                  let v5: Html = match v1 {
                    Some(v2: String) => {
                      let v3: Html = escape(v2)
                      v3
                    }
                    None => {
                      let v4: Html = text("none")
                      v4
                    }
                  }
                  v5
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: String = "x"
                  let v1: Option[String] = Some(v0)
                  let v3: Html = text("x")
                  v3
                }
            "#]],
        );
    }

    #[test]
    fn should_saturate_a_float_to_int_conversion() {
        check(
            FlatProgramBuilder::new()
                .function("big", [], Ty::Int, |t| t.float_to_int(t.float(1e10)))
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                fn big@f0() -> Int {
                  let v0: Float = 10000000000
                  let v1: Int = float_to_int(v0)
                  v1
                }

                -- after --
                fn big@f0() -> Int {
                  let v0: Float = 10000000000
                  let v1: Int = 2147483647
                  v1
                }
            "#]],
        );
    }

    #[test]
    fn should_select_an_arm_through_a_folded_equality() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.match_(t.eq(FlatType::STRING, t.str("a"), t.str("a")), |m| {
                        m.arm(Pat::True, |t, _| t.text("same"));
                        m.arm(Pat::False, |t, _| t.text("other"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "a"
                  let v1: String = "a"
                  let v2: Bool = string_eq(v0, v1)
                  let v5: Html = match v2 {
                    true => {
                      let v3: Html = text("same")
                      v3
                    }
                    false => {
                      let v4: Html = text("other")
                      v4
                    }
                  }
                  v5
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: String = "a"
                  let v1: String = "a"
                  let v2: Bool = true
                  let v3: Html = text("same")
                  v3
                }
            "#]],
        );
    }

    #[test]
    fn should_fold_an_escaped_literal_into_text() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.html_concat([t.text("a "), t.escape(t.str("<b>")), t.text(" c")])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("a ")
                  let v1: String = "<b>"
                  let v2: Html = escape(v1)
                  let v3: Html = text(" c")
                  let v4: Html = concat(v0, v2, v3)
                  v4
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("a ")
                  let v1: String = "<b>"
                  let v2: Html = text("<b>")
                  let v3: Html = text(" c")
                  let v4: Html = concat(v0, v2, v3)
                  v4
                }
            "#]],
        );
    }

    #[test]
    fn should_fold_literal_attributes_into_constants() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.element(
                        "p",
                        [
                            t.attr_value("class", t.str("note")),
                            t.attr_presence("hidden", t.bool(true)),
                            t.attr_presence("open", t.bool(false)),
                        ],
                        Some(t.text("text")),
                    )
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "note"
                  let v1: Bool = true
                  let v2: Bool = false
                  let v3: Html = text("text")
                  let v4: Html = element("p", {class: v0, hidden: v1, open: v2}, v3)
                  v4
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: String = "note"
                  let v1: Bool = true
                  let v2: Bool = false
                  let v3: Html = text("text")
                  let v4: Html = element("p", {class: "note", hidden}, v3)
                  v4
                }
            "#]],
        );
    }

    #[test]
    fn should_fold_an_escape_of_a_string_the_pass_makes_constant() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let name = t.str("x");
                    let greeting = t.string_concat([t.str("hi "), name]);
                    t.html_concat([t.escape(name), t.escape(greeting)])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "x"
                  let v1: String = "hi "
                  let v2: String = string_concat(v1, v0)
                  let v3: Html = escape(v0)
                  let v4: Html = escape(v2)
                  let v5: Html = concat(v3, v4)
                  v5
                }

                -- after --
                entrypoint Test@e0() -> Html {
                  let v0: String = "x"
                  let v1: String = "hi "
                  let v6: String = "hi x"
                  let v3: Html = text("x")
                  let v4: Html = text("hi x")
                  let v5: Html = concat(v3, v4)
                  v5
                }
            "#]],
        );
    }

    #[test]
    fn should_fold_a_literal_bound_outside_a_loop_into_its_body() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("items", Ty::array(Ty::Int))], |t| {
                    let label = t.str("row");
                    t.html_for_unbound(t.param("items"), |t| {
                        t.element("li", [t.attr_value("title", label)], Some(t.escape(label)))
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  items@v0: Array[Int],
                ) -> Html {
                  let v1: String = "row"
                  let v4: Html = for _ in v0 {
                    let v2: Html = escape(v1)
                    let v3: Html = element("li", {title: v1}, v2)
                    v3
                  }
                  v4
                }

                -- after --
                entrypoint Test@e0(
                  items@v0: Array[Int],
                ) -> Html {
                  let v1: String = "row"
                  let v4: Html = for _ in v0 {
                    let v2: Html = text("row")
                    let v3: Html = element("li", {title: "row"}, v2)
                    v3
                  }
                  v4
                }
            "#]],
        );
    }
}
