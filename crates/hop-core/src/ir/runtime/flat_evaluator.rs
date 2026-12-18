use std::collections::HashMap;
use std::rc::Rc;

use crate::hop::typing::{ComparableType, NumericType};
use crate::html::{BLOCKED_URL, encode_uri_component, url_filter};
use crate::ir::document_shell::DocumentShell;
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::{
    ArrayLoopKind, FlatArrayFold, FlatArrayLoop, FlatBinding, FlatBlock, FlatFor, FlatFunction,
    FlatMatch, FlatOp, FlatOptionMap, FlatProgram, OptionMapKind,
};
use crate::ir::function_id::FunctionId;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::ir_page::IrPage;
use crate::ir::marker_kind::MarkerKind;
use crate::ir::runtime::bounded_vec::BoundedVec;
use crate::ir::runtime::eval_error::EvalError;
use crate::ir::runtime::test_run::{AssertionFailure, TestRun};
use crate::ir::runtime::value::{
    Closure, Env, Html, HtmlAttribute, HtmlNode, MAX_ARRAY_LENGTH, MAX_STRING_LENGTH, Value,
};
use crate::ir::wire_format::write_encoded;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::type_name::TypeName;

#[derive(Clone, Copy)]
pub struct Limits {
    /// The most frames that may be active at once, one for each call of a
    /// function and each application of a closure.
    pub call_depth: usize,
    /// The most ops one evaluation of a function from outside may evaluate.
    pub op_count: usize,
}

#[cfg(test)]
impl Limits {
    pub const FUZZ: Limits = Limits {
        call_depth: 12,
        op_count: 5_000,
    };
}

const ARRAY_LENGTH_LIMIT_ERROR: EvalError = EvalError::ArrayLength {
    limit: MAX_ARRAY_LENGTH,
};

const STRING_LENGTH_LIMIT_ERROR: EvalError = EvalError::StringLength {
    limit: MAX_STRING_LENGTH,
};

pub fn evaluate_page<'a>(
    program: &'a FlatProgram,
    pages: &[IrPage],
    page_name: &TypeName,
    args: HashMap<AttributeName, Value<'a>>,
    shell: Option<&DocumentShell>,
    limits: Limits,
) -> Result<String, EvalError> {
    let page = pages
        .iter()
        .find(|page| &page.name == page_name)
        .expect("the program compiles the page");

    let head = match &page.head {
        Some(head) => evaluate_entrypoint(program, *head, args.clone(), limits)?,
        None => String::new(),
    };
    let body = evaluate_entrypoint(program, page.body, args, limits)?;

    Ok(match shell {
        Some(shell) => format!(
            "{}{head}{}{body}{}",
            shell.before_head, shell.after_head, shell.after_body
        ),
        None => head + &body,
    })
}

pub fn evaluate_entrypoint<'a>(
    program: &'a FlatProgram,
    entrypoint_id: EntrypointId,
    args: HashMap<AttributeName, Value<'a>>,
    limits: Limits,
) -> Result<String, EvalError> {
    let value = invoke_entrypoint(program, entrypoint_id, args, limits)?;
    let mut markup = String::new();
    value.unwrap_html().write(&mut markup);
    Ok(markup)
}

fn invoke_entrypoint<'a>(
    program: &'a FlatProgram,
    entrypoint_id: EntrypointId,
    mut args: HashMap<AttributeName, Value<'a>>,
    limits: Limits,
) -> Result<Value<'a>, EvalError> {
    let entrypoint = &program.entrypoints[entrypoint_id.index()];
    let mut env = Env::default();
    for param in &entrypoint.parameters {
        let value = args
            .remove(param.name())
            .expect("the caller passes every parameter");
        env.bindings.push((param.binder.var, value));
    }
    evaluate_block(&entrypoint.body, env, program, None, 1, &mut 0, limits)
}

/// Evaluate a test, a function without parameters that tests, in the run.
/// An assertion that fails does not end the test. A test that the evaluator
/// cannot evaluate within its limits ends there, and the run keeps the
/// assertions that failed before it.
pub fn evaluate_test<'a>(
    program: &'a FlatProgram,
    function: FunctionId,
    run: &mut TestRun<'a>,
    limits: Limits,
) -> Result<(), EvalError> {
    let decl = program
        .functions
        .iter()
        .find(|decl| decl.function.id == function)
        .expect("the program declares the test");
    evaluate_function(program, decl, Vec::new(), Some(run), 0, &mut 0, limits)?;
    Ok(())
}

fn evaluate_function<'a>(
    program: &'a FlatProgram,
    decl: &'a FlatFunction,
    args: Vec<Value<'a>>,
    run: Option<&mut TestRun<'a>>,
    depth: usize,
    op_count: &mut usize,
    limits: Limits,
) -> Result<Value<'a>, EvalError> {
    if depth >= limits.call_depth {
        return Err(EvalError::CallDepth {
            limit: limits.call_depth,
        });
    }
    let bindings = decl
        .parameters
        .iter()
        .map(|param| param.binder.var)
        .zip(args)
        .collect();
    evaluate_block(
        &decl.body,
        Env {
            parent: None,
            bindings,
        },
        program,
        run,
        depth + 1,
        op_count,
        limits,
    )
}

fn evaluate_block<'a>(
    block: &'a FlatBlock,
    mut env: Env<'a>,
    program: &'a FlatProgram,
    mut run: Option<&mut TestRun<'a>>,
    depth: usize,
    op_count: &mut usize,
    limits: Limits,
) -> Result<Value<'a>, EvalError> {
    for binding in &block.bindings {
        *op_count += 1;
        if *op_count > limits.op_count {
            return Err(EvalError::OpCount {
                limit: limits.op_count,
            });
        }
        let value = evaluate_op(
            binding,
            &mut env,
            program,
            run.as_deref_mut(),
            depth,
            op_count,
            limits,
        )?;
        env.bindings.push((binding.binder.var, value));
    }
    Ok(env[&block.result].clone())
}

fn evaluate_apply<'a>(
    closure: &Closure<'a>,
    args: Vec<Value<'a>>,
    program: &'a FlatProgram,
    run: Option<&mut TestRun<'a>>,
    depth: usize,
    op_count: &mut usize,
    limits: Limits,
) -> Result<Value<'a>, EvalError> {
    if depth >= limits.call_depth {
        return Err(EvalError::CallDepth {
            limit: limits.call_depth,
        });
    }
    match closure {
        Closure::Lambda { lambda, captures } => {
            let body_env = Env {
                parent: None,
                bindings: lambda
                    .captures
                    .iter()
                    .chain(&lambda.parameters)
                    .map(|binder| binder.var)
                    .zip(captures.iter().cloned().chain(args))
                    .collect(),
            };
            evaluate_block(
                &lambda.body,
                body_env,
                program,
                run,
                depth + 1,
                op_count,
                limits,
            )
        }
        Closure::Setter => {
            unreachable!("only mut code applies a setter, and no mut code is evaluated")
        }
    }
}

fn enter_arm<'a>(match_: &'a FlatMatch, env: &mut Env<'a>) -> (&'a FlatBlock, Env<'a>) {
    let subject = &env[&match_.subject];
    let (arm, bound) = match_
        .arms
        .iter()
        .find_map(|arm| {
            let mut bound = Vec::new();
            subject
                .matches(&arm.pattern, &mut bound)
                .then_some((arm, bound))
        })
        .unwrap();
    let env = Env {
        parent: env.freeze(),
        bindings: bound,
    };
    (&arm.body, env)
}

/// Evaluate the op of a binding.
fn evaluate_op<'a>(
    binding: &'a FlatBinding,
    env: &mut Env<'a>,
    program: &'a FlatProgram,
    mut run: Option<&mut TestRun<'a>>,
    depth: usize,
    op_count: &mut usize,
    limits: Limits,
) -> Result<Value<'a>, EvalError> {
    Ok(match &binding.op {
        FlatOp::Data(op) => evaluate_data_op(op, env)?,

        FlatOp::State(initial) => Value::Tuple(Rc::new([
            env[initial].clone(),
            Value::Closure(Rc::new(Closure::Setter)),
        ])),

        FlatOp::Interval(..) | FlatOp::KeydownListener(_) => Value::Tuple(Rc::new([])),

        FlatOp::AssertEq(assertion, left, right) => {
            let run = run.expect("only a block that tests asserts");
            let (left, right) = (&env[left], &env[right]);
            if !left.equals(right) {
                run.failures.push(AssertionFailure {
                    assertion: *assertion,
                    left: left.clone(),
                    right: right.clone(),
                });
            }
            Value::Tuple(Rc::new([]))
        }

        FlatOp::HtmlText(content) => Value::Html(Html::new(HtmlNode::Text(content.as_str()))?),

        FlatOp::HtmlSlot(content) => Value::Html(Html::new(HtmlNode::Concat(vec![
            Html::new(HtmlNode::Comment(Rc::from(MarkerKind::Open.data())))?,
            env[content].clone().unwrap_html(),
            Html::new(HtmlNode::Comment(Rc::from(MarkerKind::Close.data())))?,
        ]))?),

        FlatOp::HtmlSeparator => Value::Html(Html::new(HtmlNode::Comment(Rc::from(
            MarkerKind::Separator.data(),
        )))?),

        FlatOp::HtmlEscape(string) => Value::Html(Html::new(HtmlNode::Escape(
            env[string].as_string().clone(),
        ))?),

        FlatOp::HtmlConcat(parts) => Value::Html(Html::new(HtmlNode::Concat(
            parts
                .iter()
                .map(|part| env[part].clone().unwrap_html())
                .collect(),
        ))?),

        FlatOp::HtmlElement(FlatHtmlElement {
            element,
            attributes,
            children,
            value,
            checked,
            ..
        }) => {
            let mut rendered = Vec::new();
            for (name, attribute) in attributes {
                match attribute {
                    FlatAttribute::Value(value) => rendered.push(HtmlAttribute {
                        name: name.clone(),
                        value: Some(env[value].as_string().clone()),
                    }),
                    FlatAttribute::Presence(present) => {
                        if env[present].as_bool() {
                            rendered.push(HtmlAttribute {
                                name: name.clone(),
                                value: None,
                            });
                        }
                    }
                    FlatAttribute::Constant(value) => rendered.push(HtmlAttribute {
                        name: name.clone(),
                        value: value.as_ref().map(|value| value.as_str().into()),
                    }),
                }
            }
            let children = match children {
                Some(children) => env[children].clone().unwrap_html(),
                None => Html::new(HtmlNode::Concat(Vec::new()))?,
            };
            let value = value.map(|value| env[&value].as_string().clone());
            let checked = checked.map(|checked| env[&checked].as_bool());
            Value::Html(Html::new(HtmlNode::Element {
                element: element.clone(),
                attributes: rendered,
                children,
                value,
                checked,
            })?)
        }

        FlatOp::Call(function, args) => {
            let values = args.iter().map(|arg| env[arg].clone()).collect();
            let callee = program
                .functions
                .iter()
                .find(|decl| decl.function.id == *function)
                .unwrap();
            evaluate_function(program, callee, values, run, depth, op_count, limits)?
        }

        FlatOp::Island(function, args) => {
            let values: Vec<Value<'a>> = args.iter().map(|arg| env[arg].clone()).collect();
            let mut open = format!("{}{}[[", MarkerKind::IslandOpen.data(), function.index());
            for (index, value) in values.iter().enumerate() {
                if index > 0 {
                    open.push(',');
                }
                write_encoded(value, &mut open);
            }
            open.push_str("]]");
            let callee = program
                .functions
                .iter()
                .find(|decl| decl.function.id == *function)
                .unwrap();
            let content = evaluate_function(program, callee, values, run, depth, op_count, limits)?
                .unwrap_html();
            Value::Html(Html::new(HtmlNode::Concat(vec![
                Html::new(HtmlNode::Comment(Rc::from(open)))?,
                content,
                Html::new(HtmlNode::Comment(Rc::from(MarkerKind::IslandClose.data())))?,
            ]))?)
        }

        FlatOp::Match(match_) => {
            let (body, env) = enter_arm(match_, env);
            evaluate_block(body, env, program, run, depth, op_count, limits)?
        }

        FlatOp::HtmlFor(FlatFor {
            var: loop_var,
            array,
            body,
            ..
        }) => {
            let mut parts = Vec::new();
            let items = env[array].clone();
            let parent = env.freeze();
            for item in items.as_array() {
                let env = Env {
                    parent: parent.clone(),
                    bindings: loop_var
                        .iter()
                        .map(|binder| (binder.var, item.clone()))
                        .collect(),
                };
                let part = evaluate_block(
                    body,
                    env,
                    program,
                    run.as_deref_mut(),
                    depth,
                    op_count,
                    limits,
                )?;
                parts.push(part.unwrap_html());
            }
            Value::Html(Html::new(HtmlNode::Concat(parts))?)
        }

        FlatOp::ArrayLoop(FlatArrayLoop {
            kind,
            var: loop_var,
            array,
            body,
        }) => {
            let items = env[array].clone();
            let parent = env.freeze();
            let mut out = Vec::new();
            for item in items.as_array() {
                let env = Env {
                    parent: parent.clone(),
                    bindings: vec![(loop_var.var, item.clone())],
                };
                let value = evaluate_block(
                    body,
                    env,
                    program,
                    run.as_deref_mut(),
                    depth,
                    op_count,
                    limits,
                )?;
                match kind {
                    ArrayLoopKind::Filter if value.as_bool() => out.push(item.clone()),
                    ArrayLoopKind::Filter => {}
                    ArrayLoopKind::Map => out.push(value),
                    ArrayLoopKind::All if !value.as_bool() => return Ok(Value::Bool(false)),
                    ArrayLoopKind::Any if value.as_bool() => return Ok(Value::Bool(true)),
                    ArrayLoopKind::Find if value.as_bool() => {
                        return Ok(Value::Option(Some(Rc::new(item.clone()))));
                    }
                    ArrayLoopKind::All | ArrayLoopKind::Any | ArrayLoopKind::Find => {}
                }
            }
            match kind {
                ArrayLoopKind::All => Value::Bool(true),
                ArrayLoopKind::Any => Value::Bool(false),
                ArrayLoopKind::Find => Value::Option(None),
                ArrayLoopKind::Filter | ArrayLoopKind::Map => Value::Array(Rc::new(
                    BoundedVec::new(out).ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
                )),
            }
        }

        FlatOp::ArrayFold(FlatArrayFold {
            acc,
            var,
            array,
            init,
            body,
        }) => {
            let items = env[array].clone();
            let mut value = env[init].clone();
            let parent = env.freeze();
            for item in items.as_array() {
                let env = Env {
                    parent: parent.clone(),
                    bindings: vec![(acc.var, value), (var.var, item.clone())],
                };
                value = evaluate_block(
                    body,
                    env,
                    program,
                    run.as_deref_mut(),
                    depth,
                    op_count,
                    limits,
                )?;
            }
            value
        }

        FlatOp::OptionMap(FlatOptionMap {
            kind,
            var,
            option,
            body,
        }) => match env[option].as_option() {
            Some(inner) => {
                let bindings = vec![(var.var, inner.clone())];
                let env = Env {
                    parent: env.freeze(),
                    bindings,
                };
                let value = evaluate_block(
                    body,
                    env,
                    program,
                    run.as_deref_mut(),
                    depth,
                    op_count,
                    limits,
                )?;
                match kind {
                    OptionMapKind::Map => Value::Option(Some(Rc::new(value))),
                    OptionMapKind::AndThen => value,
                }
            }
            None => Value::Option(None),
        },

        FlatOp::Lambda(id, captures) => Value::Closure(Rc::new(Closure::Lambda {
            lambda: program
                .lambdas
                .iter()
                .find(|lambda| lambda.id == *id)
                .unwrap(),
            captures: captures.iter().map(|name| env[name].clone()).collect(),
        })),

        FlatOp::Apply(closure, args) => {
            let args = args.iter().map(|arg| env[arg].clone()).collect();
            let closure = env[closure].as_closure();
            evaluate_apply(closure, args, program, run, depth, op_count, limits)?
        }
    })
}

fn evaluate_data_op<'a>(op: &IrDataOp, env: &Env<'a>) -> Result<Value<'a>, EvalError> {
    Ok(match op {
        IrDataOp::StringLiteral(value) => Value::String(value.as_str().into()),
        IrDataOp::IntLiteral(value) => Value::Int(*value),
        IrDataOp::FloatLiteral(value) => Value::Float(*value),
        IrDataOp::BoolLiteral(value) => Value::Bool(*value),
        IrDataOp::FieldAccess(record, field) => {
            let record = env[record].as_record();
            let (_, value) = record.iter().find(|(name, _)| name == field).unwrap();
            value.clone()
        }
        IrDataOp::TupleIndex(tuple, index) => match &env[tuple] {
            Value::Tuple(elements) => elements[*index].clone(),
            value => panic!("expected a Tuple value, found {value:?}"),
        },
        IrDataOp::Array(elements) => Value::Array(Rc::new(
            BoundedVec::new(elements.iter().map(|e| env[e].clone()))
                .ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
        )),
        IrDataOp::Tuple(elements) => {
            Value::Tuple(elements.iter().map(|e| env[e].clone()).collect())
        }
        IrDataOp::Record(fields) => Value::Record(
            fields
                .iter()
                .map(|(name, value)| (name.clone(), env[value].clone()))
                .collect(),
        ),
        IrDataOp::Enum(variant_name, fields) => Value::Enum(
            variant_name.clone(),
            fields
                .iter()
                .map(|(name, value)| (name.clone(), env[value].clone()))
                .collect(),
        ),
        IrDataOp::OptionSome(inner) => Value::Option(Some(Rc::new(env[inner].clone()))),
        IrDataOp::OptionNone => Value::Option(None),
        IrDataOp::StringConcat(parts) => {
            let length: usize = parts.iter().map(|part| env[part].as_string().len()).sum();
            if length > MAX_STRING_LENGTH {
                return Err(STRING_LENGTH_LIMIT_ERROR);
            }
            Value::String(
                parts
                    .iter()
                    .map(|part| &**env[part].as_string())
                    .collect::<String>()
                    .into(),
            )
        }
        IrDataOp::NumericAdd(NumericType::Int, left, right) => {
            Value::Int(env[left].as_int().wrapping_add(env[right].as_int()))
        }
        IrDataOp::NumericAdd(NumericType::Float, left, right) => {
            Value::Float(env[left].as_float() + env[right].as_float())
        }
        IrDataOp::NumericSubtract(NumericType::Int, left, right) => {
            Value::Int(env[left].as_int().wrapping_sub(env[right].as_int()))
        }
        IrDataOp::NumericSubtract(NumericType::Float, left, right) => {
            Value::Float(env[left].as_float() - env[right].as_float())
        }
        IrDataOp::NumericMultiply(NumericType::Int, left, right) => {
            Value::Int(env[left].as_int().wrapping_mul(env[right].as_int()))
        }
        IrDataOp::NumericMultiply(NumericType::Float, left, right) => {
            Value::Float(env[left].as_float() * env[right].as_float())
        }
        IrDataOp::NumericDivide(NumericType::Int, left, right) => {
            let (a, b) = (env[left].as_int(), env[right].as_int());
            Value::Int(match b {
                0 => 0,
                _ => match a.wrapping_rem(b) {
                    r if r != 0 && (r < 0) != (b < 0) => a.wrapping_div(b) - 1,
                    _ => a.wrapping_div(b),
                },
            })
        }
        IrDataOp::NumericDivide(NumericType::Float, left, right) => {
            Value::Float(env[left].as_float() / env[right].as_float())
        }
        IrDataOp::IntRemainder(left, right) => {
            let (a, b) = (env[left].as_int(), env[right].as_int());
            Value::Int(match b {
                0 => a,
                _ => match a.wrapping_rem(b) {
                    r if r != 0 && (r < 0) != (b < 0) => r + b,
                    r => r,
                },
            })
        }
        IrDataOp::Equals(_, left, right) => Value::Bool(env[left].equals(&env[right])),
        IrDataOp::LessThan(ComparableType::Int, left, right) => {
            Value::Bool(env[left].as_int() < env[right].as_int())
        }
        IrDataOp::LessThan(ComparableType::Float, left, right) => {
            Value::Bool(env[left].as_float() < env[right].as_float())
        }
        IrDataOp::LessThanOrEqual(ComparableType::Int, left, right) => {
            Value::Bool(env[left].as_int() <= env[right].as_int())
        }
        IrDataOp::LessThanOrEqual(ComparableType::Float, left, right) => {
            Value::Bool(env[left].as_float() <= env[right].as_float())
        }
        IrDataOp::ArrayFromRange(left, right) => Value::Array(Rc::new(
            BoundedVec::new((env[left].as_int()..env[right].as_int()).map(Value::Int))
                .ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
        )),
        IrDataOp::ArrayFromRangeInclusive(left, right) => Value::Array(Rc::new(
            BoundedVec::new((env[left].as_int()..=env[right].as_int()).map(Value::Int))
                .ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
        )),
        IrDataOp::NumericNegation(NumericType::Int, operand) => {
            Value::Int(env[operand].as_int().wrapping_neg())
        }
        IrDataOp::NumericNegation(NumericType::Float, operand) => {
            Value::Float(-env[operand].as_float())
        }
        IrDataOp::BoolNegation(operand) => Value::Bool(!env[operand].as_bool()),
        IrDataOp::ArrayLength(operand) => Value::Int(env[operand].as_array().len() as i32),
        IrDataOp::StringContains(string, other) => {
            Value::Bool(env[string].as_string().contains(&**env[other].as_string()))
        }
        IrDataOp::StringStartsWith(string, other) => Value::Bool(
            env[string]
                .as_string()
                .starts_with(&**env[other].as_string()),
        ),
        IrDataOp::StringEndsWith(string, other) => {
            Value::Bool(env[string].as_string().ends_with(&**env[other].as_string()))
        }
        IrDataOp::StringEncodeUriComponent(operand) => {
            let encoded = encode_uri_component(env[operand].as_string());
            if encoded.len() > MAX_STRING_LENGTH {
                return Err(STRING_LENGTH_LIMIT_ERROR);
            }
            Value::String(encoded.into())
        }
        IrDataOp::StringLength(operand) => {
            Value::Int(env[operand].as_string().chars().count() as i32)
        }
        IrDataOp::StringSlice(string, start, end) => Value::String(
            string_slice(
                env[string].as_string(),
                env[start].as_int(),
                env[end].as_int(),
            )
            .into(),
        ),
        IrDataOp::ArrayIsEmpty(operand) => Value::Bool(env[operand].as_array().is_empty()),
        IrDataOp::ArrayGet(array, index) => Value::Option(
            usize::try_from(env[index].as_int())
                .ok()
                .and_then(|index| env[array].as_array().get(index))
                .map(|element| Rc::new(element.clone())),
        ),
        IrDataOp::ArrayConcat(left, right) => Value::Array(Rc::new(
            BoundedVec::new(
                env[left]
                    .as_array()
                    .iter()
                    .chain(env[right].as_array().iter())
                    .cloned(),
            )
            .ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
        )),
        IrDataOp::ArraySlice(array, start, end) => {
            let array = env[array].as_array();
            let start = (env[start].as_int().max(0) as usize).min(array.len());
            let end = (env[end].as_int().max(0) as usize).clamp(start, array.len());
            Value::Array(Rc::new(
                BoundedVec::new(array[start..end].iter().cloned())
                    .ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
            ))
        }
        IrDataOp::ArrayEnumerate(operand) => {
            Value::Array(Rc::new(
                BoundedVec::new(env[operand].as_array().iter().enumerate().map(
                    |(index, element)| {
                        Value::Tuple(Rc::new([Value::Int(index as i32), element.clone()]))
                    },
                ))
                .ok_or(ARRAY_LENGTH_LIMIT_ERROR)?,
            ))
        }
        IrDataOp::IntToString(operand) => Value::String(env[operand].as_int().to_string().into()),
        IrDataOp::UrlFilter(operand) => {
            let url = env[operand].as_string();
            match url_filter(url) {
                BLOCKED_URL => Value::String(BLOCKED_URL.into()),
                _ => Value::String(Rc::clone(url)),
            }
        }
        IrDataOp::FloatToInt(operand) => Value::Int(env[operand].as_float() as i32),
        IrDataOp::IntToFloat(operand) => Value::Float(env[operand].as_int() as f64),
    })
}

pub(crate) fn string_slice(string: &str, start: i32, end: i32) -> &str {
    let start = start.max(0) as usize;
    let end = (end.max(0) as usize).max(start);
    let from = string
        .char_indices()
        .nth(start)
        .map_or(string.len(), |(offset, _)| offset);
    let until = string[from..]
        .char_indices()
        .nth(end - start)
        .map_or(string.len(), |(offset, _)| from + offset);
    &string[from..until]
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::counting_allocator;
    use crate::hop::typing::{ComparableType, NumericType, Ty};
    use crate::ir::flat_program::FlatProgram;
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_program_generator::{random_entrypoint_args, random_program};
    use crate::ir::flat_type::FlatType;
    use crate::ir::flat_type_declarations_builder::FlatTypeDeclarationsBuilder;
    use crate::ir::runtime::value_builder::ValueBuilder;
    use expect_test::{Expect, expect};

    #[test]
    fn fuzz_random_programs_evaluate_without_panicking() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            for (entrypoint, args) in random_entrypoint_args(&program, u)? {
                let _ = evaluate_entrypoint(&program, entrypoint, args, Limits::FUZZ);
            }
            Ok(())
        });
    }

    #[test]
    fn fuzz_random_programs_render_markup_that_parses_back_to_their_html() {
        fn expected_tree(html: &Html<'_>, text: &mut String, out: &mut String) {
            match html.node() {
                HtmlNode::Text(content) => text.push_str(content),
                HtmlNode::Comment(data) => {
                    flush_text(text, out);
                    out.push_str(&format!("<!--{data}-->"));
                }
                HtmlNode::Escape(content) => text.push_str(content),
                HtmlNode::Element {
                    element,
                    attributes,
                    children,
                    value,
                    checked,
                    ..
                } => {
                    flush_text(text, out);
                    out.push_str(&format!("<{}", element.as_str()));
                    let pushed = value
                        .iter()
                        .filter(|_| !element.writes_value_as_content())
                        .map(|value| ("value", Some(value)));
                    let ticked = (*checked == Some(true)).then_some(("checked", None));
                    for (name, value) in attributes
                        .iter()
                        .map(|attribute| (attribute.name.as_str(), attribute.value.as_ref()))
                        .chain(pushed)
                        .chain(ticked)
                    {
                        out.push_str(&format!(" {name}"));
                        if let Some(value) = value.filter(|v| !v.is_empty()) {
                            out.push_str(&format!("={value:?}"));
                        }
                    }
                    out.push('>');
                    if let Some(value) = value.iter().find(|_| element.writes_value_as_content()) {
                        text.push_str(value);
                    }
                    if !element.is_void() {
                        expected_tree(children, text, out);
                        flush_text(text, out);
                        out.push_str(&format!("</{}>", element.as_str()));
                    }
                }
                HtmlNode::Concat(parts) => {
                    for part in parts {
                        expected_tree(part, text, out);
                    }
                }
            }
        }

        fn flush_text(text: &mut String, out: &mut String) {
            if !text.is_empty() {
                out.push_str(&format!("{text:?}"));
                text.clear();
            }
        }

        fn parsed_tree(node: &markup5ever_rcdom::Handle, out: &mut String) {
            for child in node.children.borrow().iter() {
                match &child.data {
                    markup5ever_rcdom::NodeData::Text { contents } => {
                        out.push_str(&format!("{:?}", &**contents.borrow()));
                    }
                    markup5ever_rcdom::NodeData::Element { name, attrs, .. } => {
                        let tag = &*name.local;
                        out.push_str(&format!("<{tag}"));
                        for attribute in attrs.borrow().iter() {
                            out.push_str(&format!(" {}", &*attribute.name.local));
                            if !attribute.value.is_empty() {
                                out.push_str(&format!("={:?}", &*attribute.value));
                            }
                        }
                        out.push('>');
                        if !crate::html::HtmlElementKind::parse(tag)
                            .is_some_and(|kind| kind.is_void())
                        {
                            parsed_tree(child, out);
                            out.push_str(&format!("</{tag}>"));
                        }
                    }
                    markup5ever_rcdom::NodeData::Comment { contents } => {
                        out.push_str(&format!("<!--{contents}-->"));
                    }
                    data => panic!("the markup parses to {data:?}"),
                }
            }
        }

        arbtest::arbtest(|u| {
            use html5ever::tendril::TendrilSink;
            let program = random_program(u);
            for (entrypoint, args) in random_entrypoint_args(&program, u)? {
                let html = match invoke_entrypoint(&program, entrypoint, args, Limits::FUZZ) {
                    Ok(value) => value.unwrap_html(),
                    Err(_) => continue,
                };
                let mut markup = String::new();
                html.write(&mut markup);
                let mut expected = String::new();
                let mut text = String::new();
                expected_tree(&html, &mut text, &mut expected);
                flush_text(&mut text, &mut expected);
                let dom = html5ever::parse_fragment(
                    markup5ever_rcdom::RcDom::default(),
                    Default::default(),
                    html5ever::QualName::new(
                        None,
                        html5ever::ns!(html),
                        html5ever::local_name!("body"),
                    ),
                    Vec::new(),
                    false,
                )
                .one(markup.as_str());
                let mut parsed = String::new();
                parsed_tree(&dom.document.children.borrow()[0], &mut parsed);
                assert_eq!(parsed, expected, "the markup is {markup:?}");
            }
            Ok(())
        });
    }

    #[test]
    fn count_allocations_in_random_programs() {
        const ARBTEST_SIZE_BYTES: u64 = 65_536;
        let mut generation_allocs = 0;
        let mut evaluation_allocs = 0;
        for seed in 0..32u64 {
            arbtest::arbtest(|u| {
                let allocations = counting_allocator::allocations();
                let program = random_program(u);
                generation_allocs += counting_allocator::allocations() - allocations;

                let allocations = counting_allocator::allocations();
                for (entrypoint, args) in random_entrypoint_args(&program, u)? {
                    let _ = evaluate_entrypoint(&program, entrypoint, args, Limits::FUZZ);
                }
                evaluation_allocs += counting_allocator::allocations() - allocations;
                Ok(())
            })
            .seed(seed << 32 | ARBTEST_SIZE_BYTES);
        }
        expect![[r#"
            program generation: 5927945 allocations
            program evaluation: 16374 allocations
        "#]]
        .assert_eq(&format!(
            "program generation: {generation_allocs} allocations\nprogram evaluation: {evaluation_allocs} allocations\n"
        ));
    }

    fn check(
        program: FlatProgram,
        args: impl FnOnce(&ValueBuilder<'_>) -> Vec<(&'static str, Value<'static>)>,
        expected: Expect,
    ) {
        let before = program.to_string();
        let args: HashMap<AttributeName, Value<'static>> = args(&ValueBuilder::new(&program.types))
            .into_iter()
            .map(|(name, value)| (AttributeName::parse(name).unwrap(), value))
            .collect();
        let after = evaluate_entrypoint(&program, EntrypointId::new(0), args, Limits::FUZZ)
            .expect("Evaluation should succeed");
        expected.assert_eq(&format!("-- before --\n{before}\n-- after --\n{after}\n"));
    }

    #[test]
    fn should_bind_loop_names_afresh_on_each_iteration() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Items", [("items", Ty::array(Ty::String))], |t| {
                    t.element(
                        "ul",
                        [],
                        Some(t.html_for(t.param("items"), |t, item| {
                            t.element("li", vec![], Some(t.escape(item)))
                        })),
                    )
                })
                .build()
                .unwrap(),
            |v| vec![("items", v.array(vec![v.str("a<b"), v.str("c")]))],
            expect![[r#"
                -- before --
                entrypoint Items@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v4: Html = for v1: String in v0 {
                    let v2: Html = escape(v1)
                    let v3: Html = element("li", {}, v2)
                    v3
                  }
                  let v5: Html = element("ul", {}, v4)
                  v5
                }

                -- after --
                <ul><li>a&lt;b</li><li>c</li></ul>
            "#]],
        );
    }

    #[test]
    fn should_skip_the_right_operand_of_a_decided_and() {
        check(
            FlatProgramBuilder::new()
                .function("diverge", [], Ty::Bool, |t| t.call("diverge", []))
                .entrypoint("Test", [("flag", Ty::Bool)], |t| {
                    let and = t.match_(t.param("flag"), |m| {
                        m.arm(Pat::True, |t, _| t.call("diverge", []));
                        m.arm(Pat::False, |t, _| t.bool(false));
                    });
                    t.escape(t.match_(and, |m| {
                        m.arm(Pat::True, |t, _| t.str("yes"));
                        m.arm(Pat::False, |t, _| t.str("no"));
                    }))
                })
                .build()
                .unwrap(),
            |v| vec![("flag", v.bool(false))],
            expect![[r#"
                -- before --
                fn diverge@f0() -> Bool {
                  let v0: Bool = f0()
                  v0
                }
                entrypoint Test@e0(
                  flag@v1: Bool,
                ) -> Html {
                  let v4: Bool = match v1 {
                    true => {
                      let v2: Bool = f0()
                      v2
                    }
                    false => {
                      let v3: Bool = false
                      v3
                    }
                  }
                  let v7: String = match v4 {
                    true => {
                      let v5: String = "yes"
                      v5
                    }
                    false => {
                      let v6: String = "no"
                      v6
                    }
                  }
                  let v8: Html = escape(v7)
                  v8
                }

                -- after --
                no
            "#]],
        );
    }

    #[test]
    fn should_select_an_enum_arm_and_bind_its_fields() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Shape",
                [("Dot", vec![]), ("Circle", vec![("radius", Ty::Int)])],
            )
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .entrypoint("Test", [("shape", Ty::named("Shape"))], |t| {
                    t.escape(t.match_(t.param("shape"), |m| {
                        m.arm(Pat::variant("Dot", []), |t, _| t.str("dot"));
                        m.arm(
                            Pat::variant("Circle", [("radius", Pat::bind("r"))]),
                            |t, arm| t.int_to_string(arm.binding("r")),
                        );
                    }))
                })
                .build()
                .unwrap(),
            |v| {
                vec![(
                    "shape",
                    v.enum_variant_with_fields("Shape", "Circle", vec![("radius", v.int(7))]),
                )]
            },
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  shape@v0: Shape,
                ) -> Html {
                  let v4: String = match v0 {
                    Shape::Dot => {
                      let v1: String = "dot"
                      v1
                    }
                    Shape::Circle {radius@v2: Int} => {
                      let v3: String = int_to_string(v2)
                      v3
                    }
                  }
                  let v5: Html = escape(v4)
                  v5
                }

                -- after --
                7
            "#]],
        );
    }

    #[test]
    fn should_read_an_element_of_a_tuple() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    let pair = t.tuple([t.int(1), t.param("name")]);
                    t.escape(t.tuple_index(pair, 1))
                })
                .build()
                .unwrap(),
            |v| vec![("name", v.str("a<b"))],
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: Int = 1
                  let v2: Tuple[Int, String] = (v1, v0)
                  let v3: String = tuple_index(v2, 1)
                  let v4: Html = escape(v3)
                  v4
                }

                -- after --
                a&lt;b
            "#]],
        );
    }

    #[test]
    fn should_hold_an_empty_tuple_in_a_record_field() {
        let types = FlatTypeDeclarationsBuilder::new()
            .record("Holder", [("nothing", Ty::tuple([]))])
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .entrypoint("Test", [], |t| {
                    let held = t.record(t.ty(Ty::named("Holder")), [("nothing", t.tuple(vec![]))]);
                    t.escape(
                        t.int_to_string(t.array_length(t.array([t.field_access(held, "nothing")]))),
                    )
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Tuple[] = ()
                  let v1: Holder = {nothing: v0}
                  let v2: Tuple[] = v1.nothing
                  let v3: Array[Tuple[]] = [v2]
                  let v4: Int = array_length(v3)
                  let v5: String = int_to_string(v4)
                  let v6: Html = escape(v5)
                  v6
                }

                -- after --
                1
            "#]],
        );
    }

    #[test]
    fn should_read_an_element_back_out_of_a_tuple() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let pair = t.tuple([t.int(1), t.str("two")]);
                    t.match_(pair, |m| {
                        m.arm(
                            Pat::Tuple(vec![Pat::Wildcard, Pat::bind("second")]),
                            |t, arm| t.escape(arm.binding("second")),
                        );
                    })
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Int = 1
                  let v1: String = "two"
                  let v2: Tuple[Int, String] = (v0, v1)
                  let v5: Html = match v2 {
                    (_, v3: String) => {
                      let v4: Html = escape(v3)
                      v4
                    }
                  }
                  v5
                }

                -- after --
                two
            "#]],
        );
    }

    #[test]
    fn should_read_an_element_back_out_of_a_one_tuple() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let only = t.tuple([t.str("alone")]);
                    t.match_(only, |m| {
                        m.arm(Pat::Tuple(vec![Pat::bind("only")]), |t, arm| {
                            t.escape(arm.binding("only"))
                        });
                    })
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "alone"
                  let v1: Tuple[String] = (v0,)
                  let v4: Html = match v1 {
                    (v2: String,) => {
                      let v3: Html = escape(v2)
                      v3
                    }
                  }
                  v4
                }

                -- after --
                alone
            "#]],
        );
    }

    #[test]
    fn should_destructure_a_nested_tuple() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let inner = t.tuple([t.str("deep"), t.int(2)]);
                    let outer = t.tuple([t.int(1), inner]);
                    t.match_(outer, |m| {
                        m.arm(
                            Pat::Tuple(vec![
                                Pat::Wildcard,
                                Pat::Tuple(vec![Pat::bind("deep"), Pat::Wildcard]),
                            ]),
                            |t, arm| t.escape(arm.binding("deep")),
                        );
                    })
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: String = "deep"
                  let v1: Int = 2
                  let v2: Tuple[String, Int] = (v0, v1)
                  let v3: Int = 1
                  let v4: Tuple[Int, Tuple[String, Int]] = (v3, v2)
                  let v7: Html = match v4 {
                    (_, (v5: String, _)) => {
                      let v6: Html = escape(v5)
                      v6
                    }
                  }
                  v7
                }

                -- after --
                deep
            "#]],
        );
    }

    #[test]
    fn should_wrap_int_addition_at_i32_boundary() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let sum = t.add(NumericType::Int, t.int(2147483647), t.int(1));
                    t.escape(t.int_to_string(sum))
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Int = 2147483647
                  let v1: Int = 1
                  let v2: Int = int_add(v0, v1)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  v4
                }

                -- after --
                -2147483648
            "#]],
        );
    }

    #[test]
    fn should_evaluate_an_element() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    t.element("div", [], Some(t.text("Hello World")))
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("Hello World")
                  let v1: Html = element("div", {}, v0)
                  v1
                }

                -- after --
                <div>Hello World</div>
            "#]],
        );
    }

    #[test]
    fn should_escape_attribute_values_and_settle_boolean_attributes() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("cls", Ty::String), ("flag", Ty::Bool)], |t| {
                    t.element(
                        "input",
                        [
                            t.attr_value("class", t.param("cls")),
                            t.attr_presence("disabled", t.param("flag")),
                            t.attr_presence("required", t.bool(false)),
                        ],
                        None,
                    )
                })
                .build()
                .unwrap(),
            |v| vec![("cls", v.str("a\"b")), ("flag", v.bool(true))],
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  cls@v0: String,
                  flag@v1: Bool,
                ) -> Html {
                  let v2: Bool = false
                  let v3: Html = element("input", {class: v0, disabled: v1, required: v2})
                  v3
                }

                -- after --
                <input class="a&quot;b" disabled>
            "#]],
        );
    }

    #[test]
    fn should_escape_html_in_expressions() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("content", Ty::String)], |t| {
                    t.escape(t.param("content"))
                })
                .build()
                .unwrap(),
            |v| vec![("content", v.str("<script>alert('xss')</script>"))],
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  content@v0: String,
                ) -> Html {
                  let v1: Html = escape(v0)
                  v1
                }

                -- after --
                &lt;script&gt;alert('xss')&lt;/script&gt;
            "#]],
        );
    }

    #[test]
    fn should_render_if_body_when_condition_is_true() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("show", Ty::Bool)], |t| {
                    t.match_(t.param("show"), |m| {
                        m.arm(Pat::True, |t, _| {
                            t.element("div", [], Some(t.text("Visible")))
                        });
                        m.arm(Pat::False, |t, _| t.html_concat([]));
                    })
                })
                .build()
                .unwrap(),
            |v| vec![("show", v.bool(true))],
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  show@v0: Bool,
                ) -> Html {
                  let v4: Html = match v0 {
                    true => {
                      let v1: Html = text("Visible")
                      let v2: Html = element("div", {}, v1)
                      v2
                    }
                    false => {
                      let v3: Html = concat()
                      v3
                    }
                  }
                  v4
                }

                -- after --
                <div>Visible</div>
            "#]],
        );
    }

    #[test]
    fn should_skip_if_body_when_condition_is_false() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("show", Ty::Bool)], |t| {
                    t.match_(t.param("show"), |m| {
                        m.arm(Pat::True, |t, _| {
                            t.element("div", [], Some(t.text("Hidden")))
                        });
                        m.arm(Pat::False, |t, _| t.html_concat([]));
                    })
                })
                .build()
                .unwrap(),
            |v| vec![("show", v.bool(false))],
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  show@v0: Bool,
                ) -> Html {
                  let v4: Html = match v0 {
                    true => {
                      let v1: Html = text("Hidden")
                      let v2: Html = element("div", {}, v1)
                      v2
                    }
                    false => {
                      let v3: Html = concat()
                      v3
                    }
                  }
                  v4
                }

                -- after --

            "#]],
        );
    }

    #[test]
    fn should_iterate_over_array_in_for_loop() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("items", Ty::array(Ty::String))], |t| {
                    t.html_for(t.param("items"), |t, item| {
                        t.html_concat([t.element("li", vec![], Some(t.escape(item))), t.text("\n")])
                    })
                })
                .build()
                .unwrap(),
            |v| {
                vec![(
                    "items",
                    v.array(vec![v.str("Apple"), v.str("Banana"), v.str("Cherry")]),
                )]
            },
            expect![[r#"
                -- before --
                entrypoint Test@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v6: Html = for v1: String in v0 {
                    let v2: Html = escape(v1)
                    let v3: Html = element("li", {}, v2)
                    let v4: Html = text("\n")
                    let v5: Html = concat(v3, v4)
                    v5
                  }
                  v6
                }

                -- after --
                <li>Apple</li>
                <li>Banana</li>
                <li>Cherry</li>

            "#]],
        );
    }

    #[test]
    fn should_evaluate_a_recursive_function() {
        check(
            FlatProgramBuilder::new()
                .function("Sum", [("n", Ty::Int)], Ty::Int, |t| {
                    t.match_(t.lte(ComparableType::Int, t.param("n"), t.int(0)), |m| {
                        m.arm(Pat::True, |t, _| t.int(0));
                        m.arm(Pat::False, |t, _| {
                            t.add(
                                NumericType::Int,
                                t.param("n"),
                                t.call("Sum", [t.sub(NumericType::Int, t.param("n"), t.int(1))]),
                            )
                        });
                    })
                })
                .entrypoint("Test", [], |t| {
                    t.escape(t.int_to_string(t.call("Sum", [t.int(10)])))
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                fn Sum@f0(
                  n@v0: Int,
                ) -> Int {
                  let v1: Int = 0
                  let v2: Bool = int_lt_eq(v0, v1)
                  let v8: Int = match v2 {
                    true => {
                      let v3: Int = 0
                      v3
                    }
                    false => {
                      let v4: Int = 1
                      let v5: Int = int_sub(v0, v4)
                      let v6: Int = f0(v5)
                      let v7: Int = int_add(v0, v6)
                      v7
                    }
                  }
                  v8
                }
                entrypoint Test@e0() -> Html {
                  let v9: Int = 10
                  let v10: Int = f0(v9)
                  let v11: String = int_to_string(v10)
                  let v12: Html = escape(v11)
                  v12
                }

                -- after --
                55
            "#]],
        );
    }

    #[test]
    fn should_keep_a_state_for_each_application_of_a_closure_with_state_that_gives_a_value() {
        check(
            FlatProgramBuilder::new()
                .state_entrypoint("Test", [], |t| {
                    let counter = t.state_lambda([FlatType::INT], |t, params| {
                        t.tuple_index(t.state(params[0]), 0)
                    });
                    let one = t.apply(counter, [t.int(1)]);
                    let two = t.apply(counter, [t.int(2)]);
                    t.html_concat([
                        t.escape(t.int_to_string(one)),
                        t.escape(t.int_to_string(two)),
                    ])
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                state lambda l0[](
                  v0: Int,
                ) -> Int {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  v2
                }
                state entrypoint Test@e0() -> Html {
                  let v3: StateFn[Int, Int] = l0[]
                  let v4: Int = 1
                  let v5: Int = v3(v4)
                  let v6: Int = 2
                  let v7: Int = v3(v6)
                  let v8: String = int_to_string(v5)
                  let v9: Html = escape(v8)
                  let v10: String = int_to_string(v7)
                  let v11: Html = escape(v10)
                  let v12: Html = concat(v9, v11)
                  v12
                }

                -- after --
                12
            "#]],
        );
    }

    #[test]
    fn should_apply_a_closure_to_its_arguments_and_the_names_it_captures() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("base", Ty::Int)], |t| {
                    let base = t.param("base");
                    let add = t.lambda([FlatType::INT], |t, params| {
                        t.add(NumericType::Int, params[0], base)
                    });
                    let one = t.apply(add, [t.int(1)]);
                    let two = t.apply(add, [t.int(2)]);
                    t.html_concat([
                        t.escape(t.int_to_string(one)),
                        t.escape(t.int_to_string(two)),
                    ])
                })
                .build()
                .unwrap(),
            |v| vec![("base", v.int(10))],
            expect![[r#"
                -- before --
                lambda l0[
                  v3: Int,
                ](
                  v1: Int,
                ) -> Int {
                  let v2: Int = int_add(v1, v3)
                  v2
                }
                entrypoint Test@e0(
                  base@v0: Int,
                ) -> Html {
                  let v4: Fn[Int, Int] = l0[v0]
                  let v5: Int = 1
                  let v6: Int = v4(v5)
                  let v7: Int = 2
                  let v8: Int = v4(v7)
                  let v9: String = int_to_string(v6)
                  let v10: Html = escape(v9)
                  let v11: String = int_to_string(v8)
                  let v12: Html = escape(v11)
                  let v13: Html = concat(v10, v12)
                  v13
                }

                -- after --
                1112
            "#]],
        );
    }

    #[test]
    fn should_render_a_closure_a_function_takes_once_per_application() {
        check(
            FlatProgramBuilder::new()
                .function(
                    "Rows",
                    [
                        ("items", Ty::array(Ty::String)),
                        ("row", Ty::function([Ty::String], Ty::Html)),
                    ],
                    Ty::Html,
                    |t| {
                        let rows =
                            t.html_for(t.param("items"), |t, item| t.apply(t.param("row"), [item]));
                        t.element("ul", [], Some(rows))
                    },
                )
                .entrypoint("Test", [("items", Ty::array(Ty::String))], |t| {
                    let prefix = t.str("- ");
                    let row = t.lambda([FlatType::STRING], |t, params| {
                        let text = t.html_concat([t.escape(prefix), t.escape(params[0])]);
                        t.element("li", [], Some(text))
                    });
                    t.call("Rows", [t.param("items"), row])
                })
                .build()
                .unwrap(),
            |v| vec![("items", v.array(vec![v.str("a"), v.str("b")]))],
            expect![[r#"
                -- before --
                fn Rows@f0(
                  items@v0: Array[String],
                  row@v1: Fn[String, Html],
                ) -> Html {
                  let v4: Html = for v2: String in v0 {
                    let v3: Html = v1(v2)
                    v3
                  }
                  let v5: Html = element("ul", {}, v4)
                  v5
                }
                lambda l0[
                  v13: String,
                ](
                  v8: String,
                ) -> Html {
                  let v9: Html = escape(v13)
                  let v10: Html = escape(v8)
                  let v11: Html = concat(v9, v10)
                  let v12: Html = element("li", {}, v11)
                  v12
                }
                entrypoint Test@e0(
                  items@v6: Array[String],
                ) -> Html {
                  let v7: String = "- "
                  let v14: Fn[String, Html] = l0[v7]
                  let v15: Html = f0(v6, v14)
                  v15
                }

                -- after --
                <ul><li>- a</li><li>- b</li></ul>
            "#]],
        );
    }

    #[test]
    fn should_count_an_application_towards_the_call_depth() {
        let program = FlatProgramBuilder::new()
            .entrypoint("Test", [], |t| {
                // Applying the last closure applies every closure before it,
                // twelve applications deep in the frame of Test.
                let mut closure = t.lambda([], |t, _| t.int(0));
                for _ in 1..12 {
                    let inner = closure;
                    closure = t.lambda([], |t, _| {
                        t.add(NumericType::Int, t.apply(inner, []), t.int(1))
                    });
                }
                t.escape(t.int_to_string(t.apply(closure, [])))
            })
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "Program exceeded the call depth limit of 12"
        );
    }

    #[test]
    fn should_error_when_a_function_never_stops_calling_itself() {
        let program = FlatProgramBuilder::new()
            .function("Loop", [("n", Ty::Int)], Ty::Int, |t| {
                t.call("Loop", [t.add(NumericType::Int, t.param("n"), t.int(1))])
            })
            .entrypoint("Test", [], |t| {
                t.escape(t.int_to_string(t.call("Loop", [t.int(0)])))
            })
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "Program exceeded the call depth limit of 12"
        );
    }

    #[test]
    fn should_error_when_a_function_calls_itself_on_copies_of_its_argument() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Tree",
                [
                    ("Leaf", vec![]),
                    ("Node", vec![("children", Ty::array(Ty::named("Tree")))]),
                ],
            )
            .build();
        // Each call holds eight of the tree it was called with, so the tree at
        // the call depth limit has 8^11 leaves, too many to hold unless the
        // copies are shared.
        let program = FlatProgramBuilder::with_types(types)
            .function("Grow", [("tree", Ty::named("Tree"))], Ty::Int, |t| {
                let tree = t.param("tree");
                let children = t.array([tree; 8]);
                let node = t.enum_variant_with_fields(
                    t.ty(Ty::named("Tree")),
                    "Node",
                    [("children", children)],
                );
                t.call("Grow", [node])
            })
            .entrypoint("Test", [], |t| {
                let leaf = t.enum_variant_with_fields(t.ty(Ty::named("Tree")), "Leaf", []);
                t.escape(t.int_to_string(t.call("Grow", [leaf])))
            })
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "Program exceeded the call depth limit of 12"
        );
    }

    #[test]
    fn should_give_ranges_at_the_int_bounds() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let min = t.int(i32::MIN);
                    let max = t.int(i32::MAX);
                    let below_max = t.int(i32::MAX - 1);
                    let five = t.int(5);
                    let ranges = [
                        t.array_from_range(five, min),
                        t.array_from_range(min, min),
                        t.array_from_range(max, max),
                        t.array_from_range(below_max, max),
                        t.array_from_range_inclusive(five, min),
                        t.array_from_range_inclusive(min, min),
                        t.array_from_range_inclusive(max, max),
                    ];
                    t.html_concat(ranges.map(|range| {
                        let items = t.html_for(range, |t, n| {
                            t.html_concat([t.escape(t.int_to_string(n)), t.text(",")])
                        });
                        t.html_concat([items, t.text("|")])
                    }))
                })
                .build()
                .unwrap(),
            |_| vec![],
            expect![[r#"
                -- before --
                entrypoint Test@e0() -> Html {
                  let v0: Int = -2147483648
                  let v1: Int = 2147483647
                  let v2: Int = 2147483646
                  let v3: Int = 5
                  let v4: Array[Int] = array_from_range(v3, v0)
                  let v5: Array[Int] = array_from_range(v0, v0)
                  let v6: Array[Int] = array_from_range(v1, v1)
                  let v7: Array[Int] = array_from_range(v2, v1)
                  let v8: Array[Int] = array_from_range_inclusive(v3, v0)
                  let v9: Array[Int] = array_from_range_inclusive(v0, v0)
                  let v10: Array[Int] = array_from_range_inclusive(v1, v1)
                  let v16: Html = for v11: Int in v4 {
                    let v12: String = int_to_string(v11)
                    let v13: Html = escape(v12)
                    let v14: Html = text(",")
                    let v15: Html = concat(v13, v14)
                    v15
                  }
                  let v17: Html = text("|")
                  let v18: Html = concat(v16, v17)
                  let v24: Html = for v19: Int in v5 {
                    let v20: String = int_to_string(v19)
                    let v21: Html = escape(v20)
                    let v22: Html = text(",")
                    let v23: Html = concat(v21, v22)
                    v23
                  }
                  let v25: Html = text("|")
                  let v26: Html = concat(v24, v25)
                  let v32: Html = for v27: Int in v6 {
                    let v28: String = int_to_string(v27)
                    let v29: Html = escape(v28)
                    let v30: Html = text(",")
                    let v31: Html = concat(v29, v30)
                    v31
                  }
                  let v33: Html = text("|")
                  let v34: Html = concat(v32, v33)
                  let v40: Html = for v35: Int in v7 {
                    let v36: String = int_to_string(v35)
                    let v37: Html = escape(v36)
                    let v38: Html = text(",")
                    let v39: Html = concat(v37, v38)
                    v39
                  }
                  let v41: Html = text("|")
                  let v42: Html = concat(v40, v41)
                  let v48: Html = for v43: Int in v8 {
                    let v44: String = int_to_string(v43)
                    let v45: Html = escape(v44)
                    let v46: Html = text(",")
                    let v47: Html = concat(v45, v46)
                    v47
                  }
                  let v49: Html = text("|")
                  let v50: Html = concat(v48, v49)
                  let v56: Html = for v51: Int in v9 {
                    let v52: String = int_to_string(v51)
                    let v53: Html = escape(v52)
                    let v54: Html = text(",")
                    let v55: Html = concat(v53, v54)
                    v55
                  }
                  let v57: Html = text("|")
                  let v58: Html = concat(v56, v57)
                  let v64: Html = for v59: Int in v10 {
                    let v60: String = int_to_string(v59)
                    let v61: Html = escape(v60)
                    let v62: Html = text(",")
                    let v63: Html = concat(v61, v62)
                    v63
                  }
                  let v65: Html = text("|")
                  let v66: Html = concat(v64, v65)
                  let v67: Html = concat(v18, v26, v34, v42, v50, v58, v66)
                  v67
                }

                -- after --
                |||2147483646,||-2147483648,|2147483647,|
            "#]],
        );
    }

    #[test]
    fn should_error_when_a_range_is_too_long() {
        let program = FlatProgramBuilder::new()
            .entrypoint("Test", [], |t| {
                let all = t.array_from_range_inclusive(t.int(i32::MIN), t.int(i32::MAX));
                t.escape(t.int_to_string(t.array_length(all)))
            })
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "An array exceeded the array length limit of 10000000"
        );
    }

    #[test]
    fn should_error_when_a_string_is_too_long() {
        let program = FlatProgramBuilder::new()
            .entrypoint("Test", [], |t| {
                let mut string = t.str("x");
                for _ in 0..24 {
                    string = t.string_concat([string, string]);
                }
                t.escape(string)
            })
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "A string exceeded the string length limit of 10000000 bytes"
        );
    }

    #[test]
    fn should_error_when_html_is_too_large() {
        let program = FlatProgramBuilder::new()
            .entrypoint("Test", [], |t| {
                let mut string = t.str("x");
                for _ in 0..23 {
                    string = t.string_concat([string, string]);
                }
                let first = t.escape(string);
                let second = t.escape(string);
                t.html_concat(vec![first, second])
            })
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "An Html value exceeded the Html size limit of 10000000"
        );
    }

    #[test]
    fn should_error_when_a_function_calls_itself_in_each_element_of_a_loop() {
        let program = FlatProgramBuilder::new()
            .function("Tree", [("n", Ty::Int)], Ty::Html, |t| {
                let n = t.param("n");
                let deeper = t.lt(ComparableType::Int, n, t.int(10));
                t.match_(deeper, |m| {
                    m.arm(Pat::True, |t, _| {
                        let three = t.array_from_range_inclusive(t.int(1), t.int(3));
                        t.html_for_unbound(three, |t| {
                            t.call("Tree", [t.add(NumericType::Int, n, t.int(1))])
                        })
                    });
                    m.arm(Pat::False, |t, _| t.text("leaf"));
                })
            })
            .entrypoint("Test", [], |t| t.call("Tree", [t.int(0)]))
            .build()
            .unwrap();
        let result =
            evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new(), Limits::FUZZ);
        assert_eq!(
            result.unwrap_err().to_string(),
            "An evaluation exceeded the op count limit of 5000"
        );
    }
}
