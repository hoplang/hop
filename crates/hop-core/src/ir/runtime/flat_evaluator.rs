use std::cell::Cell;
use std::collections::{BTreeMap, HashMap};
use std::rc::Rc;

use crate::hop::typing::{ComparableType, NumericType};
use crate::html::{BLOCKED_URL, HtmlElementKind, encode_uri_component, url_filter};
use crate::ir::document_shell::DocumentShell;
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::{
    ArrayLoopKind, FlatArrayLoop, FlatBinding, FlatBlock, FlatFor, FlatFunction, FlatMatch, FlatOp,
    FlatOptionMap, FlatProgram, OptionMapKind,
};
use crate::ir::flat_type::{FlatType, IrModifier};
use crate::ir::flat_type_declarations::FlatRecord;
use crate::ir::function_id::FunctionId;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::ir_page::IrPage;
use crate::ir::runtime::bounded_vec::BoundedVec;
use crate::ir::runtime::eval_error::EvalError;
use crate::ir::runtime::state::{
    Interval, IterationKey, MutationTransaction, RenderTransaction, State, Step,
};
use crate::ir::runtime::test_run::{AssertionFailure, TestRun};
use crate::ir::runtime::value::{
    Closure, Env, Html, HtmlAttribute, HtmlNode, MAX_ARRAY_LENGTH, MAX_STRING_LENGTH, Value,
};
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::type_name::TypeName;

/// The most frames that may be active at once, one for each call of a
/// function and each application of a closure. A call or an application
/// that would open one more fails with a call depth limit error.
pub const MAX_CALL_DEPTH: usize = 12;

/// The most ops one evaluation of a function from outside may evaluate,
/// data and Html alike.
pub const MAX_OP_COUNT: usize = 5_000;

const ARRAY_LENGTH_LIMIT_ERROR: EvalError = EvalError::ArrayLengthLimit {
    limit: MAX_ARRAY_LENGTH,
};

const STRING_LENGTH_LIMIT_ERROR: EvalError = EvalError::StringLengthLimit {
    limit: MAX_STRING_LENGTH,
};

pub fn evaluate_page<'a>(
    program: &'a FlatProgram,
    pages: &[IrPage],
    page_name: &TypeName,
    args: HashMap<AttributeName, Value<'a>>,
    shell: Option<&DocumentShell>,
) -> Result<String, EvalError> {
    let page = pages
        .iter()
        .find(|page| &page.name == page_name)
        .ok_or_else(|| EvalError::PageNotFound {
            page: page_name.clone(),
        })?;

    let head = match &page.head {
        Some(head) => evaluate_entrypoint(program, *head, args.clone())?,
        None => String::new(),
    };
    let body = evaluate_entrypoint(program, page.body, args)?;

    let mut html = String::new();
    match shell {
        Some(shell) => {
            html.push_str(shell.before_head);
            html.push_str(&head);
            html.push_str(&shell.after_head);
            html.push_str(&body);
            html.push_str(shell.after_body);
        }
        None => {
            html.push_str(&head);
            html.push_str(&body);
        }
    }
    Ok(html)
}

pub fn evaluate_entrypoint<'a>(
    program: &'a FlatProgram,
    entrypoint_id: EntrypointId,
    args: HashMap<AttributeName, Value<'a>>,
) -> Result<String, EvalError> {
    let render = State::default().begin_render();
    let (value, _, _) = invoke_entrypoint(program, entrypoint_id, args, render)?;
    let mut markup = String::new();
    value.unwrap_html().write(&mut markup);
    Ok(markup)
}

pub(super) fn invoke_entrypoint<'a>(
    program: &'a FlatProgram,
    entrypoint_id: EntrypointId,
    mut args: HashMap<AttributeName, Value<'a>>,
    mut render: RenderTransaction<'a>,
) -> Result<(Value<'a>, State<'a>, Vec<Interval<'a>>), EvalError> {
    let entrypoint = &program.entrypoints[entrypoint_id.index()];
    let mut env = Env::default();
    for param in &entrypoint.parameters {
        let value = args
            .remove(param.name())
            .ok_or_else(|| EvalError::MissingParameter {
                entrypoint: entrypoint.name.clone(),
                param: param.name().clone(),
            })?;
        env.bindings.push((param.binder.var, value));
    }
    let value = evaluate_block(
        &entrypoint.body,
        env,
        program,
        Context::Render(&mut render),
        1,
        &mut 0,
    )?;
    let intervals = render.take_intervals();
    Ok((value, render.commit(), intervals))
}

/// Evaluate a test, a function without parameters that tests, in the run.
/// An assertion that fails does not end the test. A test that the evaluator
/// cannot evaluate within its limits ends there, and the run keeps the
/// assertions that failed before it.
pub fn evaluate_test<'a>(
    program: &'a FlatProgram,
    function: FunctionId,
    run: &mut TestRun<'a>,
) -> Result<(), EvalError> {
    let decl = program
        .functions
        .iter()
        .find(|decl| decl.function.id == function)
        .expect("the program declares the test");
    evaluate_function(program, decl, Vec::new(), Context::Test(run), 0, &mut 0)?;
    Ok(())
}

fn evaluate_function<'a>(
    program: &'a FlatProgram,
    decl: &'a FlatFunction,
    args: Vec<Value<'a>>,
    context: Context<'_, 'a>,
    depth: usize,
    op_count: &mut usize,
) -> Result<Value<'a>, EvalError> {
    if depth >= MAX_CALL_DEPTH {
        return Err(EvalError::CallDepthLimit {
            limit: MAX_CALL_DEPTH,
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
        context,
        depth + 1,
        op_count,
    )
}

fn evaluate_block<'a>(
    block: &'a FlatBlock,
    mut env: Env<'a>,
    program: &'a FlatProgram,
    mut context: Context<'_, 'a>,
    depth: usize,
    op_count: &mut usize,
) -> Result<Value<'a>, EvalError> {
    for binding in &block.bindings {
        *op_count += 1;
        if *op_count > MAX_OP_COUNT {
            return Err(EvalError::OpCountLimit {
                limit: MAX_OP_COUNT,
            });
        }
        let value = evaluate_op(
            binding,
            &mut env,
            program,
            context.reborrow(),
            depth,
            op_count,
        )?;
        env.bindings.push((binding.binder.var, value));
    }
    Ok(env[&block.result].clone())
}

fn evaluate_apply<'a>(
    closure: &Closure<'a>,
    args: Vec<Value<'a>>,
    program: &'a FlatProgram,
    context: Context<'_, 'a>,
    depth: usize,
    op_count: &mut usize,
) -> Result<Value<'a>, EvalError> {
    if depth >= MAX_CALL_DEPTH {
        return Err(EvalError::CallDepthLimit {
            limit: MAX_CALL_DEPTH,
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
                context,
                depth + 1,
                op_count,
            )
        }
        Closure::Setter(cell) => {
            let mutations = context.mutations("applies the setter of a cell");
            let [update]: [Value<'a>; 1] = args.try_into().expect("a setter takes an update");
            let current = mutations.read(*cell).clone();
            let value = evaluate_apply(
                update.as_closure(),
                vec![current],
                program,
                Context::Pure,
                depth + 1,
                op_count,
            )?;
            mutations.write(*cell, value);
            Ok(Value::Tuple(Rc::new([])))
        }
        Closure::PreventDefault(flag) | Closure::StopPropagation(flag) => {
            flag.set(true);
            Ok(Value::Tuple(Rc::new([])))
        }
    }
}

#[cfg_attr(not(test), allow(dead_code))]
pub(super) fn run_handlers<'a>(
    handlers: &[Rc<Closure<'a>>],
    mutations: &mut MutationTransaction<'a>,
    program: &'a FlatProgram,
) -> Result<bool, EvalError> {
    let prevented = Rc::new(Cell::new(false));
    let stopped = Rc::new(Cell::new(false));
    let event = Value::Record(
        FlatRecord::click_event()
            .fields
            .into_iter()
            .map(|field| {
                let value = match field.name.as_str() {
                    "prevent_default" => {
                        Value::Closure(Rc::new(Closure::PreventDefault(prevented.clone())))
                    }
                    "stop_propagation" => {
                        Value::Closure(Rc::new(Closure::StopPropagation(stopped.clone())))
                    }
                    "shift" | "ctrl" | "alt" | "meta" => Value::Bool(false),
                    name => unreachable!("a ClickEvent has no field {name}"),
                };
                (field.name, value)
            })
            .collect(),
    );
    let mut op_count = 0;
    for handler in handlers {
        evaluate_apply(
            handler,
            vec![event.clone()],
            program,
            Context::Mut(mutations),
            0,
            &mut op_count,
        )?;
        if stopped.get() {
            break;
        }
    }
    Ok(prevented.get())
}

#[cfg_attr(not(test), allow(dead_code))]
pub(super) fn run_interval_handler<'a>(
    handler: &Rc<Closure<'a>>,
    mutations: &mut MutationTransaction<'a>,
    program: &'a FlatProgram,
) -> Result<(), EvalError> {
    evaluate_apply(
        handler,
        Vec::new(),
        program,
        Context::Mut(mutations),
        0,
        &mut 0,
    )?;
    Ok(())
}

#[cfg_attr(not(test), allow(dead_code))]
pub(super) fn run_input_handler<'a>(
    handler: &Rc<Closure<'a>>,
    text: &Rc<str>,
    checked: bool,
    mutations: &mut MutationTransaction<'a>,
    program: &'a FlatProgram,
) -> Result<(), EvalError> {
    let event = Value::Record(
        FlatRecord::input_event()
            .fields
            .into_iter()
            .map(|field| {
                let value = match field.name.as_str() {
                    "value" => Value::String(text.clone()),
                    "checked" => Value::Bool(checked),
                    name => unreachable!("an InputEvent has no field {name}"),
                };
                (field.name, value)
            })
            .collect(),
    );
    evaluate_apply(
        handler,
        vec![event],
        program,
        Context::Mut(mutations),
        0,
        &mut 0,
    )?;
    Ok(())
}

fn enter_arm<'a>(match_: &'a FlatMatch, env: &mut Env<'a>) -> (usize, &'a FlatBlock, Env<'a>) {
    let subject = &env[&match_.subject];
    let (index, arm, bound) = match_
        .arms
        .iter()
        .enumerate()
        .find_map(|(index, arm)| {
            let mut bound = Vec::new();
            subject
                .matches(&arm.pattern, &mut bound)
                .then_some((index, arm, bound))
        })
        .unwrap();
    let env = Env {
        parent: env.freeze(),
        bindings: bound,
    };
    (index, &arm.body, env)
}

/// Evaluate the op of a binding. What renders enters a region of the render
/// transaction, which a pure block does not have.
fn evaluate_op<'a>(
    binding: &'a FlatBinding,
    env: &mut Env<'a>,
    program: &'a FlatProgram,
    context: Context<'_, 'a>,
    depth: usize,
    op_count: &mut usize,
) -> Result<Value<'a>, EvalError> {
    let var = binding.binder.var;
    Ok(match &binding.op {
        FlatOp::Data(op) => evaluate_data_op(op, env)?,

        FlatOp::Cell(initial) => {
            let render = context.render("binds a cell");
            let cell = render.bind_cell(var, || {
                let env = Env {
                    parent: env.freeze(),
                    bindings: Vec::new(),
                };
                evaluate_block(initial, env, program, Context::Pure, depth, op_count)
            })?;
            let setter = Value::Closure(Rc::new(Closure::Setter(cell)));
            Value::Tuple(Rc::new([render.read(cell).clone(), setter]))
        }

        FlatOp::Interval(period, handler) => {
            let render = context.render("declares an interval");
            let Value::Int(period) = env[period] else {
                panic!("the period of an interval is an Int");
            };
            render.declare_interval(var, period, env[handler].as_closure().clone());
            Value::Tuple(Rc::new([]))
        }

        FlatOp::AssertEq(assertion, left, right) => {
            let run = context.test("asserts");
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
            on_click,
            on_input,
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
            let on_click = on_click.map(|handler| env[&handler].as_closure().clone());
            let on_input = on_input.map(|handler| env[&handler].as_closure().clone());
            let value = value.map(|value| env[&value].as_string().clone());
            let checked = checked.map(|checked| env[&checked].as_bool());
            let render = context.render("binds an element");
            let identity = match element {
                HtmlElementKind::Input => render.bind_field(var, value.as_ref(), checked),
                _ => render.bind_element(var),
            };
            Value::Html(Html::new(HtmlNode::Element {
                element: element.clone(),
                attributes: rendered,
                children,
                value,
                checked,
                on_click,
                on_input,
                identity,
            })?)
        }

        FlatOp::Call(function, args) => {
            let values = args.iter().map(|arg| env[arg].clone()).collect();
            let callee = program
                .functions
                .iter()
                .find(|decl| decl.function.id == *function)
                .unwrap();
            match callee.modifier {
                IrModifier::Mut | IrModifier::Test => {
                    evaluate_function(program, callee, values, context, depth, op_count)?
                }
                IrModifier::Pure if callee.return_type != FlatType::Html => {
                    evaluate_function(program, callee, values, Context::Pure, depth, op_count)?
                }
                IrModifier::Pure | IrModifier::State => {
                    let render = context.render("calls a function that renders");
                    render.enter(Step::Call(var));
                    let value = evaluate_function(
                        program,
                        callee,
                        values,
                        Context::Render(&mut *render),
                        depth,
                        op_count,
                    )?;
                    render.exit();
                    value
                }
            }
        }

        FlatOp::Match(match_) => {
            let (index, body, env) = enter_arm(match_, env);
            match context {
                Context::Render(render) => {
                    render.enter(Step::Arm(var, index));
                    let value = evaluate_block(
                        body,
                        env,
                        program,
                        Context::Render(&mut *render),
                        depth,
                        op_count,
                    )?;
                    render.exit();
                    value
                }
                context => evaluate_block(body, env, program, context, depth, op_count)?,
            }
        }

        FlatOp::HtmlFor(FlatFor {
            var: loop_var,
            array,
            key,
            body,
        }) => {
            let render = context.render("renders a loop");
            let mut parts = Vec::new();
            let mut occurrences: BTreeMap<IterationKey, usize> = BTreeMap::new();
            let items = env[array].clone();
            let key = key.map(|key| env[&key].clone());
            let parent = env.freeze();
            for (index, item) in items.as_array().iter().enumerate() {
                let env = Env {
                    parent: parent.clone(),
                    bindings: loop_var
                        .iter()
                        .map(|binder| (binder.var, item.clone()))
                        .collect(),
                };
                let key = match &key {
                    Some(key) => IterationKey::from_value(evaluate_apply(
                        key.as_closure(),
                        vec![item.clone()],
                        program,
                        Context::Pure,
                        depth,
                        op_count,
                    )?),
                    None => IterationKey::Int(index as i32),
                };
                let occurrence = occurrences.entry(key.clone()).or_default();
                render.enter(Step::Iteration(var, key, *occurrence));
                *occurrence += 1;
                let part = evaluate_block(
                    body,
                    env,
                    program,
                    Context::Render(&mut *render),
                    depth,
                    op_count,
                )?;
                render.exit();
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
                let value = evaluate_block(body, env, program, Context::Pure, depth, op_count)?;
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
                let value = evaluate_block(body, env, program, Context::Pure, depth, op_count)?;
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
            match &**closure {
                Closure::Lambda { lambda, .. }
                    if (lambda.modifier == IrModifier::State
                        || lambda.return_type == FlatType::Html) =>
                {
                    let render = context.render("applies a closure that renders");
                    render.enter(Step::Apply(var, lambda.id));
                    let value = evaluate_apply(
                        closure,
                        args,
                        program,
                        Context::Render(&mut *render),
                        depth,
                        op_count,
                    )?;
                    render.exit();
                    value
                }
                Closure::Lambda { lambda, .. } if lambda.modifier == IrModifier::Pure => {
                    evaluate_apply(closure, args, program, Context::Pure, depth, op_count)?
                }
                Closure::Lambda { .. }
                | Closure::Setter(_)
                | Closure::PreventDefault(_)
                | Closure::StopPropagation(_) => {
                    evaluate_apply(closure, args, program, context, depth, op_count)?
                }
            }
        }
    })
}

enum Context<'t, 'a> {
    Pure,
    Render(&'t mut RenderTransaction<'a>),
    Mut(&'t mut MutationTransaction<'a>),
    Test(&'t mut TestRun<'a>),
}

impl<'t, 'a> Context<'t, 'a> {
    fn reborrow(&mut self) -> Context<'_, 'a> {
        match self {
            Context::Pure => Context::Pure,
            Context::Render(render) => Context::Render(render),
            Context::Mut(mutations) => Context::Mut(mutations),
            Context::Test(run) => Context::Test(run),
        }
    }

    fn render(self, what: &str) -> &'t mut RenderTransaction<'a> {
        match self {
            Context::Render(render) => render,
            Context::Pure | Context::Mut(_) | Context::Test(_) => {
                panic!("only a block that renders {what}")
            }
        }
    }

    fn mutations(self, what: &str) -> &'t mut MutationTransaction<'a> {
        match self {
            Context::Mut(mutations) => mutations,
            Context::Pure | Context::Render(_) | Context::Test(_) => {
                panic!("only a block that mutates {what}")
            }
        }
    }

    fn test(self, what: &str) -> &'t mut TestRun<'a> {
        match self {
            Context::Test(run) => run,
            Context::Pure | Context::Render(_) | Context::Mut(_) => {
                panic!("only a block that tests {what}")
            }
        }
    }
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
        IrDataOp::StringEncodeUriComponent(operand) => {
            let encoded = encode_uri_component(env[operand].as_string());
            if encoded.len() > MAX_STRING_LENGTH {
                return Err(STRING_LENGTH_LIMIT_ERROR);
            }
            Value::String(encoded.into())
        }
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
    use crate::ir::runtime::clicks::clicks;
    use crate::ir::runtime::value_builder::ValueBuilder;
    use crate::symbols::function_name::FunctionName;
    use arbitrary::Unstructured;
    use expect_test::{Expect, expect};
    use std::collections::BTreeSet;

    #[test]
    fn fuzz_random_programs_evaluate_without_panicking() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            for (entrypoint, args) in random_entrypoint_args(&program, u)? {
                match evaluate_entrypoint(&program, entrypoint, args) {
                    Ok(_)
                    | Err(
                        EvalError::CallDepthLimit { .. }
                        | EvalError::StringLengthLimit { .. }
                        | EvalError::ArrayLengthLimit { .. }
                        | EvalError::HtmlSizeLimit { .. }
                        | EvalError::OpCountLimit { .. },
                    ) => {}
                    Err(error) => panic!("{error}"),
                }
            }
            Ok(())
        });
    }

    #[test]
    fn fuzz_random_programs_render_markup_that_parses_back_to_their_html() {
        fn expected_tree(html: &Html<'_>, text: &mut String, out: &mut String) {
            match html.node() {
                HtmlNode::Text(content) => text.push_str(content),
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
                    let pushed = value.iter().map(|value| ("value", Some(value)));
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
                    data => panic!("the markup parses to {data:?}"),
                }
            }
        }

        arbtest::arbtest(|u| {
            use html5ever::tendril::TendrilSink;
            let program = random_program(u);
            for (entrypoint, args) in random_entrypoint_args(&program, u)? {
                let render = State::default().begin_render();
                let html = match invoke_entrypoint(&program, entrypoint, args, render) {
                    Ok((value, _, _)) => value.unwrap_html(),
                    Err(
                        EvalError::CallDepthLimit { .. }
                        | EvalError::StringLengthLimit { .. }
                        | EvalError::ArrayLengthLimit { .. }
                        | EvalError::HtmlSizeLimit { .. }
                        | EvalError::OpCountLimit { .. },
                    ) => continue,
                    Err(error) => panic!("{error}"),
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
                    let _ = evaluate_entrypoint(&program, entrypoint, args);
                }
                evaluation_allocs += counting_allocator::allocations() - allocations;
                Ok(())
            })
            .seed(seed << 32 | ARBTEST_SIZE_BYTES);
        }
        expect![[r#"
            program generation: 3115884 allocations
            program evaluation: 16129 allocations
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
        let after = evaluate_entrypoint(&program, EntrypointId::new(0), args)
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
    fn should_keep_a_cell_for_each_application_of_a_closure_with_state_that_gives_a_value() {
        check(
            FlatProgramBuilder::new()
                .state_entrypoint("Test", [], |t| {
                    let counter = t.state_lambda([FlatType::INT], |t, params| {
                        t.tuple_index(t.cell(|_| params[0]), 0)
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
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    v0
                  }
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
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
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
        assert_eq!(
            result.unwrap_err().to_string(),
            "An evaluation exceeded the op count limit of 5000"
        );
    }

    #[test]
    fn should_error_when_required_param_not_provided() {
        let program = FlatProgramBuilder::new()
            .entrypoint("Test", [("name", Ty::String)], |t| {
                t.escape(t.param("name"))
            })
            .build()
            .unwrap();
        let result = evaluate_entrypoint(&program, EntrypointId::new(0), HashMap::new());
        assert_eq!(
            result.unwrap_err(),
            EvalError::MissingParameter {
                entrypoint: FunctionName::parse("Test").unwrap(),
                param: AttributeName::parse("name").unwrap(),
            }
        );
    }

    fn clicks_are_equal<'a>(
        program: &'a FlatProgram,
        state: &State<'a>,
        a: &[Rc<Closure<'a>>],
        b: &[Rc<Closure<'a>>],
    ) -> bool {
        let (mut a_mutations, mut b_mutations) = (state.begin_mutations(), state.begin_mutations());
        match (
            run_handlers(a, &mut a_mutations, program),
            run_handlers(b, &mut b_mutations, program),
        ) {
            (Ok(_), Ok(_)) => a_mutations.commit() == b_mutations.commit(),
            (Err(a), Err(b)) => a == b,
            _ => false,
        }
    }

    fn observations_are_equal<'a>(
        program: &'a FlatProgram,
        state: &State<'a>,
        a: &Html<'a>,
        b: &Html<'a>,
    ) -> bool {
        let (mut a_markup, mut b_markup) = (String::new(), String::new());
        a.write(&mut a_markup);
        b.write(&mut b_markup);
        let (a_clicks, b_clicks) = (clicks(a), clicks(b));
        a_markup == b_markup
            && a_clicks.len() == b_clicks.len()
            && a_clicks
                .iter()
                .zip(&b_clicks)
                .all(|((a_node, a), (b_node, b))| {
                    a_node == b_node && clicks_are_equal(program, state, a, b)
                })
    }

    /// How many times `follow_clicks` draws arguments for the entrypoints of
    /// a program. Generating a program costs far more than evaluating it, so
    /// each program is evaluated on several.
    const ARGUMENT_SETS: usize = 4;

    /// How many clicks `follow_clicks` follows after the first render of an
    /// entrypoint, each followed by a render, unless a render has nothing to
    /// click or hits a limit of the evaluator.
    const CLICKS: usize = 8;

    /// Follow clicks on `program` as a page does. For each of `ARGUMENT_SETS`
    /// argument sets, each entrypoint is invoked on the state its invocation
    /// before left, then up to `CLICKS` clicks follow, each followed by an
    /// invocation on the same arguments. After each invocation, check that
    /// each node occurs at most once in the Html, and that the state the
    /// invocation leaves is a fixed point: invoking again on it with the
    /// same arguments gives the same Html and the same state.
    fn follow_clicks(program: &FlatProgram, u: &mut Unstructured<'_>) -> arbitrary::Result<()> {
        // The state of each entrypoint, in the order the program declares
        // them, which each invocation takes from the one before it and the
        // mutations of the click after it.
        let mut states = Vec::new();
        for _ in 0..ARGUMENT_SETS {
            let invocations = random_entrypoint_args(program, u)?;
            states.resize(invocations.len(), State::default());
            for ((entrypoint, args), state) in invocations.into_iter().zip(&mut states) {
                for _ in 0..=CLICKS {
                    let render = state.begin_render();
                    let (value, new_state, _) =
                        match invoke_entrypoint(program, entrypoint, args.clone(), render) {
                            Ok(evaluated) => evaluated,
                            // A cell keeps a value from an earlier invocation or
                            // a click, so a range between two cells may exceed
                            // the array length limit where the Flat program does
                            // not.
                            Err(
                                EvalError::CallDepthLimit { .. }
                                | EvalError::ArrayLengthLimit { .. }
                                | EvalError::StringLengthLimit { .. }
                                | EvalError::HtmlSizeLimit { .. }
                                | EvalError::OpCountLimit { .. },
                            ) => break,
                            Err(error) => panic!("{error}"),
                        };
                    let html = value.unwrap_html();
                    // Each node occurs at most once in the Html.
                    let mut nodes = BTreeSet::new();
                    let mut pending = vec![&html];
                    while let Some(part) = pending.pop() {
                        match part.node() {
                            HtmlNode::Element {
                                children, identity, ..
                            } => {
                                assert!(nodes.insert(*identity), "node {identity:?} occurs twice");
                                pending.push(children);
                            }
                            HtmlNode::Concat(parts) => pending.extend(parts),
                            HtmlNode::Text(_) | HtmlNode::Escape(_) => {}
                        }
                    }
                    let targets = clicks(&html);
                    // Invoking on the new state gives the same result and
                    // state.
                    let (again, again_state, _) = invoke_entrypoint(
                        program,
                        entrypoint,
                        args.clone(),
                        new_state.begin_render(),
                    )
                    .unwrap();
                    assert!(observations_are_equal(
                        program,
                        &new_state,
                        &again.unwrap_html(),
                        &html
                    ));
                    assert_eq!(again_state, new_state);
                    *state = new_state;
                    if targets.is_empty() {
                        break;
                    }
                    // A click whose handler reaches a limit of the evaluator
                    // performs nothing to compare.
                    let handlers = &u.choose(&targets)?.1;
                    let mut mutations = state.begin_mutations();
                    let ran =
                        run_handlers(handlers, &mut mutations, program).map(|_| mutations.commit());
                    match ran {
                        Ok(clicked) => *state = clicked,
                        Err(
                            EvalError::CallDepthLimit { .. }
                            | EvalError::ArrayLengthLimit { .. }
                            | EvalError::StringLengthLimit { .. }
                            | EvalError::HtmlSizeLimit { .. }
                            | EvalError::OpCountLimit { .. },
                        ) => break,
                        Err(error) => panic!("{error}"),
                    }
                }
            }
        }
        Ok(())
    }

    #[test]
    fn fuzz_random_programs_keep_cells_and_clicks_and_evaluate_to_a_fixed_point() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            follow_clicks(&program, u)
        });
    }
}
