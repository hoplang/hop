use std::collections::HashMap;

use crate::display::join;
use crate::hop::typing::{CaseVar, Decision, NumericType, compile_decision_tree};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::{
    ArrayLoopKind, FlatArrayLoop, FlatBinding, FlatBlock, FlatMatch, FlatOp, FlatOptionMap,
    FlatProgram, OptionMapKind,
};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::runtime::value::Value;
use crate::ir::value_id::ValueId;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::field_name::FieldName;

use super::analysis::{Analysis, Computation, LoopKind, MatchKind, analyze};
use super::printer::Printer;
use super::template;
use super::types;

pub fn emit(program: &FlatProgram, entrypoints: &[(&str, EntrypointId)]) -> String {
    let analysis = analyze(program);
    let mut out = Printer::default();
    out.line("// @flow strict");
    out.line(super::RUNTIME_IMPORT);
    out.line("import { ASSERT } from \"./probes.js\";");
    out.line(
        "/*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from \"./runtime.js\"; */",
    );
    out.line(
        "/*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */",
    );
    types::write_declarations(program, &mut out);
    for (index, (root, element)) in analysis.templates.roots().iter().enumerate() {
        out.line(format!(
            "const t{index} /*: () => DomElement */ = $.template({});",
            template::shape(&analysis, *root, element)
        ));
    }
    for function in &program.functions {
        if function.modifier == IrModifier::Test {
            continue;
        }
        let reactive =
            function.modifier == IrModifier::State || function.return_type == FlatType::Html;
        let scope = reactive.then_some("s");
        let parameters = scope
            .map(|scope| format!("{scope} /*: Scope */"))
            .into_iter()
            .chain(function.parameters.iter().map(|parameter| {
                let typ = types::value(&parameter.binder.typ, reactive);
                format!("{} /*: {typ} */", parameter.binder.var)
            }));
        out.line(format!(
            "function f{}({}) /*: {} */ {{",
            function.function.id,
            join(parameters, ", "),
            types::value(&function.return_type, reactive)
        ));
        out.nest(|out| {
            write_block(out, program, &analysis, scope, &function.body, "return");
        });
        out.line("}");
    }
    for lambda in &program.lambdas {
        if !(lambda.modifier == IrModifier::State || lambda.return_type == FlatType::Html) {
            continue;
        }
        let names = join(lambda.captures.iter().map(|capture| capture.var), ", ");
        let captures = join(
            lambda
                .captures
                .iter()
                .map(|capture| types::value(&capture.typ, true)),
            ", ",
        );
        let parameters: String = lambda
            .parameters
            .iter()
            .map(|p| format!(", {} /*: {} */", p.var, types::value(&p.typ, true)))
            .collect();
        out.line(format!(
            "function {}(s /*: Scope */, [{names}] /*: Readonly<[{captures}]> */{parameters}) /*: {} */ {{",
            lambda.id,
            types::value(&lambda.return_type, true)
        ));
        out.nest(|out| {
            write_block(out, program, &analysis, Some("s"), &lambda.body, "return");
        });
        out.line("}");
    }
    for (function, entrypoint) in entrypoints {
        let entry = &program.entrypoints[entrypoint.index()];
        let args: Vec<String> = entry
            .parameters
            .iter()
            .map(|parameter| {
                let name = js_string(parameter.name.as_str());
                format!("{name}: {}", types::data(&parameter.binder.typ))
            })
            .collect();
        let args = match args.is_empty() {
            true => "{}".to_string(),
            false => format!("{{ {} }}", args.join(", ")),
        };
        out.line(format!(
            "export function {function}(s /*: Scope */, args /*: {args} */) /*: Html */ {{"
        ));
        out.nest(|out| {
            for parameter in &entry.parameters {
                let var = parameter.binder.var;
                let name = js_string(parameter.name.as_str());
                let typ = types::data(&parameter.binder.typ);
                out.line(format!("const {var} /*: {typ} */ = args[{name}];"));
            }
            write_block(out, program, &analysis, Some("s"), &entry.body, "return");
        });
        out.line("}");
    }
    out.finish()
}

pub fn args_json(args: &[(AttributeName, Value<'_>)]) -> String {
    let mut out = String::from("{");
    for (index, (name, value)) in args.iter().enumerate() {
        if index > 0 {
            out.push(',');
        }
        out.push_str(&js_string(name.as_str()));
        out.push(':');
        value_json(value, &mut out);
    }
    out.push('}');
    out
}

fn value_json(value: &Value<'_>, out: &mut String) {
    let fields = |out: &mut String, fields: &[(FieldName, Value<'_>)]| {
        for (index, (name, value)) in fields.iter().enumerate() {
            if index > 0 {
                out.push(',');
            }
            out.push_str(&js_string(name.as_str()));
            out.push(':');
            value_json(value, out);
        }
    };
    let elements = |out: &mut String, elements: &mut dyn Iterator<Item = &Value<'_>>| {
        out.push('[');
        for (index, element) in elements.enumerate() {
            if index > 0 {
                out.push(',');
            }
            value_json(element, out);
        }
        out.push(']');
    };
    match value {
        Value::String(string) => out.push_str(&js_string(string)),
        Value::Bool(bool) => out.push_str(&bool.to_string()),
        Value::Int(int) => out.push_str(&int.to_string()),
        Value::Float(float) if float.is_finite() => out.push_str(&format!("{float:?}")),
        Value::Float(_) => panic!("JSON has no non-finite numbers"),
        Value::Array(array) => elements(out, &mut array.iter()),
        Value::Tuple(tuple) => elements(out, &mut tuple.iter()),
        Value::Record(record) => {
            out.push('{');
            fields(out, record);
            out.push('}');
        }
        Value::Enum(variant, variant_fields) => {
            out.push_str(&format!("{{\"_tag\":{}", js_string(variant.as_str())));
            if !variant_fields.is_empty() {
                out.push(',');
            }
            fields(out, variant_fields);
            out.push('}');
        }
        Value::Option(None) => out.push_str("{\"_tag\":\"None\"}"),
        Value::Option(Some(inner)) => {
            out.push_str("{\"_tag\":\"Some\",\"value\":");
            value_json(inner, out);
            out.push('}');
        }
        Value::Html(_) | Value::Closure(_) => panic!("a page argument is data"),
    }
}

pub(super) fn read(analysis: &Analysis, var: ValueId) -> String {
    if analysis.reactivity.is_tracked(var) {
        format!("$.read({var})")
    } else {
        format!("{var}")
    }
}

pub(super) fn tracked(analysis: &Analysis, var: ValueId) -> String {
    if analysis.reactivity.is_static(var) {
        format!("$.constant({var})")
    } else {
        format!("{var}")
    }
}

fn write_block(
    out: &mut Printer,
    program: &FlatProgram,
    analysis: &Analysis,
    scope: Option<&str>,
    block: &FlatBlock,
    finish: &str,
) {
    for binding in &block.bindings {
        write_binding(out, program, analysis, scope, binding);
    }
    let result = match scope {
        Some(_) => tracked(analysis, block.result),
        None => read(analysis, block.result),
    };
    out.line(format!("{finish} {result};"));
}

fn write_binding(
    out: &mut Printer,
    program: &FlatProgram,
    analysis: &Analysis,
    scope: Option<&str>,
    binding: &FlatBinding,
) {
    let var = binding.binder.var;
    let html = binding.binder.typ == FlatType::Html;
    let computation = analysis.reactivity.computation(var);
    let folded = analysis.folds.is_folded(var);
    let sources = || join(analysis.reactivity.sources(var), ", ");
    let lift = |code: String| match computation {
        Some(Computation::Show) => {
            let scope = scope.expect("render code has a scope");
            format!(
                "$.show({scope}, $.memo({scope}, [{}], () => {code}))",
                sources()
            )
        }
        Some(Computation::Memo) if folded => format!("() => {code}"),
        Some(Computation::Memo) => {
            let scope = scope.expect("render code has a scope");
            format!("$.memo({scope}, [{}], () => {code})", sources())
        }
        None => code,
    };
    let annotation = match &binding.binder.typ {
        FlatType::Data(typ) if folded => format!("() => {}", types::data(typ)),
        typ => types::value(typ, analysis.reactivity.is_tracked(var)),
    };
    let binder = format!("{var} /*: {annotation} */");
    match &binding.op {
        FlatOp::Data(op) => {
            out.line(format!("const {binder} = {};", lift(data_op(analysis, op))));
        }
        FlatOp::Call(id, args) => {
            let code = match analysis.types.is_render_function(*id) {
                true => {
                    let scope = scope.expect("render code has a scope");
                    let args: String = args
                        .iter()
                        .map(|arg| format!(", {}", tracked(analysis, *arg)))
                        .collect();
                    format!("f{id}($.createCallScope({scope}, {}){args})", var.index())
                }
                false => {
                    let args = join(args.iter().map(|arg| read(analysis, *arg)), ", ");
                    lift(format!("f{id}({args})"))
                }
            };
            out.line(format!("const {binder} = {code};"));
        }
        FlatOp::Lambda(id, captures) if analysis.types.is_render_closure(var) => {
            let captures = join(captures.iter().map(|c| read(analysis, *c)), ", ");
            let code = format!("$.renderFn({}, {id}, [{captures}])", id.index());
            out.line(format!("const {binder} = {};", lift(code)));
        }
        FlatOp::Lambda(id, captures) => {
            let lambda = program
                .lambdas
                .iter()
                .find(|lambda| lambda.id == *id)
                .expect("the program declares the lambda");
            let parameters = lambda
                .parameters
                .iter()
                .map(|p| format!("{} /*: {} */", p.var, types::value(&p.typ, false)));
            let arrow = format!(
                "({}) /*: {} */ => {{",
                join(parameters, ", "),
                types::value(&lambda.return_type, false)
            );
            let (head, tail) = match lambda.captures.is_empty() {
                true => (arrow, "}".to_string()),
                false => {
                    let names = lambda
                        .captures
                        .iter()
                        .map(|c| format!("{} /*: {} */", c.var, types::value(&c.typ, false)));
                    let values = captures.iter().map(|c| read(analysis, *c));
                    (
                        format!("(({}) => {arrow}", join(names, ", ")),
                        format!("}})({})", join(values, ", ")),
                    )
                }
            };
            let (head, tail) = match computation {
                Some(_) => (
                    format!(
                        "const {binder} = $.memo({}, [{}], () => {head}",
                        scope.expect("render code has a scope"),
                        sources()
                    ),
                    format!("{tail});"),
                ),
                None => (format!("const {binder} = {head}"), format!("{tail};")),
            };
            out.line(head);
            out.nest(|out| write_block(out, program, analysis, None, &lambda.body, "return"));
            out.line(tail);
        }
        FlatOp::Apply(closure, args)
            if scope.is_some() && analysis.types.is_render_closure(*closure) =>
        {
            let scope = scope.expect("render code has a scope");
            let args: String = args
                .iter()
                .map(|arg| format!(", {}", tracked(analysis, *arg)))
                .collect();
            let apply = if html { "$.applyHtml" } else { "$.apply" };
            let closure = tracked(analysis, *closure);
            out.line(format!(
                "const {binder} = {apply}({scope}, {}, {closure}{args});",
                var.index()
            ));
        }
        FlatOp::Apply(closure, args) => {
            let args = join(args.iter().map(|arg| read(analysis, *arg)), ", ");
            let code = format!("{}({args})", read(analysis, *closure));
            out.line(format!("const {binder} = {};", lift(code)));
        }
        FlatOp::ArrayLoop(FlatArrayLoop {
            var: loop_var,
            body,
            ..
        })
        | FlatOp::OptionMap(FlatOptionMap {
            var: loop_var,
            body,
            ..
        }) => {
            let (call, result) = match (&binding.op, &binding.binder.typ) {
                (FlatOp::OptionMap(map), FlatType::Data(option @ FlatDataType::Option(inner))) => {
                    let subject = read(analysis, map.option);
                    match map.kind {
                        OptionMapKind::Map => {
                            (format!("$.optionMap({subject}, "), types::data(inner))
                        }
                        OptionMapKind::AndThen => {
                            (format!("$.optionAndThen({subject}, "), types::data(option))
                        }
                    }
                }
                (FlatOp::OptionMap(_), typ) => {
                    unreachable!("an option map gives an Option, not {typ:?}")
                }
                (FlatOp::ArrayLoop(loop_), typ) => {
                    let array = read(analysis, loop_.array);
                    match (loop_.kind, typ) {
                        (ArrayLoopKind::Filter, _) => {
                            (format!("{array}.filter("), "boolean".to_string())
                        }
                        (ArrayLoopKind::Map, FlatType::Data(FlatDataType::Array(result))) => {
                            (format!("{array}.map("), types::data(result))
                        }
                        (ArrayLoopKind::Map, typ) => {
                            unreachable!("a map gives an Array, not {typ:?}")
                        }
                        (ArrayLoopKind::All, _) => {
                            (format!("{array}.every("), "boolean".to_string())
                        }
                        (ArrayLoopKind::Any, _) => {
                            (format!("{array}.some("), "boolean".to_string())
                        }
                        (ArrayLoopKind::Find, _) => {
                            (format!("$.arrayFind({array}, "), "boolean".to_string())
                        }
                    }
                }
                _ => unreachable!("the op is an array loop or an option map"),
            };
            let head = format!(
                "{call}({} /*: {} */) /*: {result} */ => {{",
                loop_var.var,
                types::data(&loop_var.typ)
            );
            let (head, tail) = match computation {
                Some(_) if folded => (format!("const {binder} = () => {head}"), "});"),
                Some(_) => (
                    format!(
                        "const {binder} = $.memo({}, [{}], () => {head}",
                        scope.expect("render code has a scope"),
                        sources()
                    ),
                    "}));",
                ),
                None => (format!("const {binder} = {head}"), "});"),
            };
            out.line(head);
            out.nest(|out| write_block(out, program, analysis, None, body, "return"));
            out.line(tail);
        }
        FlatOp::Match(match_) if analysis.reactivity.match_kind(var) == MatchKind::Data => {
            match folded {
                true => out.line(format!("const {binder} = () => {{")),
                false => out.line(format!(
                    "const {binder} = $.memo({}, [{}], () => {{",
                    scope.expect("render code has a scope"),
                    sources()
                )),
            }
            out.nest(|out| {
                write_match(out, program, analysis, None, binding, match_);
                out.line(format!("return {var};"));
            });
            out.line(if folded { "};" } else { "});" });
        }
        FlatOp::Match(match_) => {
            let scope = scope.filter(|_| analysis.reactivity.match_kind(var) != MatchKind::Plain);
            write_match(out, program, analysis, scope, binding, match_);
        }
        FlatOp::Cell(initial) => {
            out.line(format!(
                "const {binder} = $.cell({}, {}, () => {{",
                scope.expect("render code has a scope"),
                var.index()
            ));
            out.nest(|out| write_block(out, program, analysis, None, initial, "return"));
            out.line("});");
        }
        FlatOp::AssertEq(..) => unreachable!("only a test asserts"),
        FlatOp::Interval(period, handler) => {
            out.line(format!(
                "$.interval({}, {}, {period}, {handler});",
                scope.expect("render code has a scope"),
                var.index()
            ));
            out.line(format!("const {binder} = [];"));
        }
        FlatOp::HtmlText(_)
        | FlatOp::HtmlEscape(_)
        | FlatOp::HtmlConcat(_)
        | FlatOp::HtmlElement(_)
            if analysis.templates.part(var).is_some() => {}
        FlatOp::HtmlText(text) => {
            out.line(format!(
                "const {var} /*: DomText */ = $.text({});",
                js_string(text.as_str())
            ));
        }
        FlatOp::HtmlEscape(string)
            if scope.is_some() && analysis.reactivity.is_tracked(*string) =>
        {
            let scope = scope.expect("render code has a scope");
            out.line(format!("const {var} /*: DomText */ = $.text(\"\");"));
            out.line(format!(
                "$.effect({scope}, [{string}], () => {{ {var}.data = $.read({string}); }});"
            ));
        }
        FlatOp::HtmlEscape(string) => {
            let string = read(analysis, *string);
            out.line(format!("const {var} /*: DomText */ = $.text({string});"));
        }
        FlatOp::HtmlElement(_) | FlatOp::HtmlFor(_) if scope.is_none() => {
            unreachable!("only render code binds an element or renders a loop")
        }
        FlatOp::HtmlConcat(parts) => {
            out.line(format!("const {binder} = [{}];", join(parts, ", ")));
        }
        FlatOp::HtmlElement(element) => template::write(
            out,
            analysis,
            scope.expect("render code has a scope"),
            var,
            element,
        ),
        FlatOp::HtmlFor(for_) if analysis.reactivity.loop_kind(var) == LoopKind::Static => {
            let item = match &for_.var {
                Some(binder) => binder.var.to_string(),
                None => "_".to_string(),
            };
            let key = for_
                .key
                .map_or("null".to_string(), |key| read(analysis, key));
            let scope = scope.expect("render code has a scope");
            let body_scope = format!("{var}scope");
            out.line(format!(
                "const {binder} = $.each({scope}, {}, {}, {key}, ({body_scope}, {item}) => {{",
                var.index(),
                for_.array
            ));
            out.nest(|out| {
                write_block(
                    out,
                    program,
                    analysis,
                    Some(&body_scope),
                    &for_.body,
                    "return",
                );
            });
            out.line("});");
        }
        FlatOp::HtmlFor(for_) => {
            let (item, plain) = match &for_.var {
                Some(binder) if analysis.reactivity.loop_kind(var) == LoopKind::StaticItems => (
                    format!("{}s", binder.var),
                    Some(format!(
                        "const {} /*: {} */ = $.read({}s);",
                        binder.var,
                        types::data(&binder.typ),
                        binder.var
                    )),
                ),
                Some(binder) => (binder.var.to_string(), None),
                None => ("_".to_string(), None),
            };
            let key = for_
                .key
                .map_or("null".to_string(), |key| tracked(analysis, key));
            let scope = scope.expect("render code has a scope");
            let body_scope = format!("{var}scope");
            out.line(format!(
                "const {binder} = $.loopHtml({scope}, {}, {}, {key}, ({body_scope}, {item}) => {{",
                var.index(),
                tracked(analysis, for_.array)
            ));
            out.nest(|out| {
                plain.iter().for_each(|line| out.line(line));
                write_block(
                    out,
                    program,
                    analysis,
                    Some(&body_scope),
                    &for_.body,
                    "return",
                );
            });
            out.line("});");
        }
    }
}

fn write_match(
    out: &mut Printer,
    program: &FlatProgram,
    analysis: &Analysis,
    scope: Option<&str>,
    binding: &FlatBinding,
    match_: &FlatMatch,
) {
    let IrBinder { var, typ } = &binding.binder;
    let result = types::value(typ, scope.is_some());
    let patterns: Vec<_> = match_.arms.iter().map(|arm| arm.pattern.clone()).collect();
    let subject_type = analysis.types.data_type(match_.subject).clone();
    let subject_annotation = types::data(&subject_type);
    let decision = compile_decision_tree(&program.types, &patterns, subject_type);
    let tracked_arms = analysis.reactivity.match_kind(*var) == MatchKind::Tracked;
    let subject = format!("{var}s");
    let bind_subject = |out: &mut Printer| {
        let read = read(analysis, match_.subject);
        out.line(format!(
            "const {var}s /*: {subject_annotation} */ = {read};"
        ));
    };
    let values: Option<Vec<(Vec<ValueId>, Option<String>)>> = (scope.is_none() && !tracked_arms)
        .then(|| {
            match_
                .arms
                .iter()
                .map(|arm| {
                    let result = arm.body.result;
                    let mut bound = false;
                    arm.pattern
                        .for_each_binding(&mut |binder| bound |= binder.var == result);
                    match arm.body.bindings.as_slice() {
                        [] if bound => Some((vec![result], None)),
                        [] => Some((Vec::new(), Some(read(analysis, result)))),
                        [
                            FlatBinding {
                                binder,
                                op:
                                    FlatOp::Data(
                                        op @ (IrDataOp::BoolLiteral(_)
                                        | IrDataOp::IntLiteral(_)
                                        | IrDataOp::FloatLiteral(_)
                                        | IrDataOp::StringLiteral(_)),
                                    ),
                            },
                        ] if binder.var == result => {
                            Some((Vec::new(), Some(data_op(analysis, op))))
                        }
                        _ => None,
                    }
                })
                .collect()
        })
        .flatten();
    let mut leaves = vec![0; match_.arms.len()];
    count_leaves(&decision, &mut leaves);
    if values.is_none() && !tracked_arms && leaves.iter().all(|count| *count <= 1) {
        bind_subject(out);
        out.line(format!("let {var} /*: {result} */;"));
        let paths = &mut HashMap::from([(CaseVar(0), subject)]);
        statements(
            out, program, analysis, scope, binding, match_, &decision, paths,
        );
        return;
    }
    let fixed = analysis.reactivity.match_kind(*var) == MatchKind::Fixed;
    let arm_scope = format!("{var}scope");
    let mut binders = Vec::new();
    for (index, arm) in match_.arms.iter().enumerate() {
        if let Some(values) = &values {
            binders.push(values[index].0.clone());
            continue;
        }
        let mut binds = Vec::new();
        arm.pattern
            .for_each_binding(&mut |binder| binds.push(binder.clone()));
        match tracked_arms {
            true => {
                let names = join(binds.iter().map(|binder| binder.var), ", ");
                let tuple = join(
                    binds
                        .iter()
                        .map(|binder| format!("Tracked<{}>", types::data(&binder.typ))),
                    ", ",
                );
                out.line(format!(
                    "const {var}a{index} = ({arm_scope} /*: Scope */, [{names}] /*: Readonly<[{tuple}]> */) /*: {result} */ => {{"
                ));
                out.nest(|out| {
                    write_block(
                        out,
                        program,
                        analysis,
                        Some(&arm_scope),
                        &arm.body,
                        "return",
                    );
                });
            }
            false => {
                let parameters = binds
                    .iter()
                    .map(|binder| format!("{} /*: {} */", binder.var, types::data(&binder.typ)));
                out.line(format!(
                    "const {var}a{index} = ({}) /*: {result} */ => {{",
                    join(parameters, ", ")
                ));
                out.nest(|out| {
                    let scope = match fixed {
                        true => {
                            out.line(format!(
                                "const {arm_scope} /*: Scope */ = $.createArmScope({}, {}, {index});",
                                scope.expect("render code has a scope"),
                                var.index()
                            ));
                            Some(arm_scope.as_str())
                        }
                        false => scope,
                    };
                    write_block(out, program, analysis, scope, &arm.body, "return");
                });
            }
        }
        out.line("};");
        binders.push(binds.into_iter().map(|binder| binder.var).collect());
    }
    let leaf = |arm: usize, args: String| match (&values, tracked_arms) {
        (Some(values), _) => values[arm].1.clone().unwrap_or(args),
        (None, true) => format!("$.arm({arm}, {var}a{arm}, [{args}])"),
        (None, false) => format!("{var}a{arm}({args})"),
    };
    let named = tracked_arms || analysis.reactivity.is_tracked(match_.subject);
    let root = match named {
        true => subject,
        false => match_.subject.to_string(),
    };
    let paths = &mut HashMap::from([(CaseVar(0), root)]);
    let lines = tree(&decision, &binders, paths, &leaf);
    let write = |out: &mut Printer, head: &str| match lines.as_slice() {
        [line] => out.line(format!("{head} {line};")),
        _ => {
            out.line(format!("{head} ("));
            out.nest(|out| lines.iter().for_each(|line| out.line(line)));
            out.line(");");
        }
    };
    match tracked_arms {
        true => {
            let match_fn = match typ {
                FlatType::Html => "$.matchHtml",
                FlatType::Data(_) => "$.match",
            };
            out.line(format!(
                "const {var} /*: {result} */ = {match_fn}({}, {}, [{}], () => {{",
                scope.expect("render code has a scope"),
                var.index(),
                match_.subject
            ));
            out.nest(|out| {
                bind_subject(out);
                write(out, "return");
            });
            out.line("});");
        }
        false => {
            if named {
                bind_subject(out);
            }
            write(out, &format!("const {var} /*: {result} */ ="));
        }
    }
}

fn count_leaves(decision: &Decision<IrBinder<FlatDataType>, FlatDataType>, leaves: &mut [usize]) {
    match decision {
        Decision::Success(body) => leaves[body.value] += 1,
        Decision::SwitchRecord { case, .. } => count_leaves(&case.body, leaves),
        Decision::SwitchTuple { case, .. } => count_leaves(&case.body, leaves),
        Decision::SwitchBool {
            true_case,
            false_case,
            ..
        } => {
            count_leaves(&true_case.body, leaves);
            count_leaves(&false_case.body, leaves);
        }
        Decision::SwitchOption {
            some_case,
            none_case,
            ..
        } => {
            count_leaves(&some_case.body, leaves);
            count_leaves(&none_case.body, leaves);
        }
        Decision::SwitchEnum { cases, .. } => {
            for case in cases {
                count_leaves(&case.body, leaves);
            }
        }
    }
}

fn statements(
    out: &mut Printer,
    program: &FlatProgram,
    analysis: &Analysis,
    scope: Option<&str>,
    binding: &FlatBinding,
    match_: &FlatMatch,
    decision: &Decision<IrBinder<FlatDataType>, FlatDataType>,
    paths: &mut HashMap<CaseVar, String>,
) {
    let var = binding.binder.var;
    let nested = |out: &mut Printer, decision, paths: &mut HashMap<CaseVar, String>| {
        out.nest(|out| {
            statements(
                out, program, analysis, scope, binding, match_, decision, paths,
            );
        });
    };
    match decision {
        Decision::Success(body) => {
            let arm = &match_.arms[body.value];
            arm.pattern.for_each_binding(&mut |binder| {
                let source = body
                    .bindings
                    .iter()
                    .find(|binding| binding.binder.var == binder.var)
                    .expect("a leaf binds what the pattern of its arm binds")
                    .source;
                out.line(format!(
                    "const {} /*: {} */ = {};",
                    binder.var,
                    types::data(&binder.typ),
                    paths[&source]
                ));
            });
            let arm_scope = format!("{var}scope");
            let scope = match analysis.reactivity.match_kind(var) == MatchKind::Fixed {
                true => {
                    out.line(format!(
                        "const {arm_scope} /*: Scope */ = $.createArmScope({}, {}, {});",
                        scope.expect("render code has a scope"),
                        var.index(),
                        body.value
                    ));
                    Some(arm_scope.as_str())
                }
                false => scope,
            };
            write_block(
                out,
                program,
                analysis,
                scope,
                &arm.body,
                &format!("{var} ="),
            );
        }
        Decision::SwitchRecord { variable, case } => {
            let path = paths[&variable.id].clone();
            for field in &case.bindings {
                let name = js_string(field.field_name.as_str());
                paths.insert(field.var.id, format!("{path}[{name}]"));
            }
            statements(
                out, program, analysis, scope, binding, match_, &case.body, paths,
            );
        }
        Decision::SwitchTuple { variable, case } => {
            let path = paths[&variable.id].clone();
            for (index, element) in case.elements.iter().enumerate() {
                paths.insert(element.id, format!("{path}[{index}]"));
            }
            statements(
                out, program, analysis, scope, binding, match_, &case.body, paths,
            );
        }
        Decision::SwitchBool {
            variable,
            true_case,
            false_case,
        } => {
            out.line(format!("if ({}) {{", paths[&variable.id]));
            nested(out, &true_case.body, paths);
            out.line("} else {");
            nested(out, &false_case.body, paths);
            out.line("}");
        }
        Decision::SwitchOption {
            variable,
            some_case,
            none_case,
        } => {
            let path = paths[&variable.id].clone();
            paths.insert(some_case.var.id, format!("{path}.value"));
            out.line(format!("if ({path}._tag === \"None\") {{"));
            nested(out, &none_case.body, paths);
            out.line("} else {");
            nested(out, &some_case.body, paths);
            out.line("}");
        }
        Decision::SwitchEnum { variable, cases } => {
            let path = paths[&variable.id].clone();
            for case in cases {
                for field in &case.bindings {
                    let name = js_string(field.field_name.as_str());
                    paths.insert(field.var.id, format!("{path}[{name}]"));
                }
            }
            match cases.split_last() {
                None => out.line(format!("{var} = {path};")),
                Some((last, [])) => statements(
                    out, program, analysis, scope, binding, match_, &last.body, paths,
                ),
                Some((last, tested)) => {
                    for (index, case) in tested.iter().enumerate() {
                        let variant = js_string(case.variant_name.as_str());
                        match index {
                            0 => out.line(format!("if ({path}._tag === {variant}) {{")),
                            _ => out.line(format!("}} else if ({path}._tag === {variant}) {{")),
                        }
                        nested(out, &case.body, paths);
                    }
                    out.line("} else {");
                    nested(out, &last.body, paths);
                    out.line("}");
                }
            }
        }
    }
}

fn tree(
    decision: &Decision<IrBinder<FlatDataType>, FlatDataType>,
    binders: &[Vec<ValueId>],
    paths: &mut HashMap<CaseVar, String>,
    leaf: &dyn Fn(usize, String) -> String,
) -> Vec<String> {
    let branch = |lines: &mut Vec<String>, test: String, then: Vec<String>| match then.as_slice() {
        [line] => lines.push(format!("{test} ? {line} :")),
        _ => {
            lines.push(format!("{test} ? ("));
            lines.extend(then.iter().map(|line| format!("  {line}")));
            lines.push(") :".to_string());
        }
    };
    let mut lines = Vec::new();
    match decision {
        Decision::Success(body) => {
            let args = binders[body.value].iter().map(|var| {
                let binding = body
                    .bindings
                    .iter()
                    .find(|binding| binding.binder.var == *var)
                    .expect("a leaf binds what the pattern of its arm binds");
                paths[&binding.source].clone()
            });
            lines.push(leaf(body.value, join(args, ", ").to_string()));
        }
        Decision::SwitchRecord { variable, case } => {
            let path = paths[&variable.id].clone();
            for field in &case.bindings {
                let name = js_string(field.field_name.as_str());
                paths.insert(field.var.id, format!("{path}[{name}]"));
            }
            return tree(&case.body, binders, paths, leaf);
        }
        Decision::SwitchTuple { variable, case } => {
            let path = paths[&variable.id].clone();
            for (index, element) in case.elements.iter().enumerate() {
                paths.insert(element.id, format!("{path}[{index}]"));
            }
            return tree(&case.body, binders, paths, leaf);
        }
        Decision::SwitchBool {
            variable,
            true_case,
            false_case,
        } => {
            let path = paths[&variable.id].clone();
            let then = tree(&true_case.body, binders, paths, leaf);
            let otherwise = tree(&false_case.body, binders, paths, leaf);
            match (then.as_slice(), otherwise.as_slice()) {
                ([then], [otherwise]) if then == "true" && otherwise == "false" => lines.push(path),
                ([then], [otherwise]) if then == "false" && otherwise == "true" => {
                    lines.push(format!("!{path}"));
                }
                _ => {
                    branch(&mut lines, path, then);
                    lines.extend(otherwise);
                }
            }
        }
        Decision::SwitchOption {
            variable,
            some_case,
            none_case,
        } => {
            let path = paths[&variable.id].clone();
            paths.insert(some_case.var.id, format!("{path}.value"));
            let none = tree(&none_case.body, binders, paths, leaf);
            let some = tree(&some_case.body, binders, paths, leaf);
            match (none.as_slice(), some.as_slice()) {
                ([none], [some]) if none == "true" && some == "false" => {
                    lines.push(format!("{path}._tag === \"None\""));
                }
                ([none], [some]) if none == "false" && some == "true" => {
                    lines.push(format!("{path}._tag === \"Some\""));
                }
                _ => {
                    branch(&mut lines, format!("{path}._tag === \"None\""), none);
                    lines.extend(some);
                }
            }
        }
        Decision::SwitchEnum { variable, cases } => {
            let path = paths[&variable.id].clone();
            for case in cases {
                for field in &case.bindings {
                    let name = js_string(field.field_name.as_str());
                    paths.insert(field.var.id, format!("{path}[{name}]"));
                }
            }
            let Some((last, tested)) = cases.split_last() else {
                return vec![path];
            };
            for case in tested {
                let test = format!("{path}._tag === {}", js_string(case.variant_name.as_str()));
                branch(&mut lines, test, tree(&case.body, binders, paths, leaf));
            }
            lines.extend(tree(&last.body, binders, paths, leaf));
        }
    }
    lines
}

fn data_op(analysis: &Analysis, op: &IrDataOp) -> String {
    let r = |var: &ValueId| read(analysis, *var);
    let object_fields = |fields: &[(FieldName, ValueId)]| {
        let fields = fields
            .iter()
            .map(|(name, value)| format!("{}: {}", js_string(name.as_str()), r(value)));
        join(fields, ", ").to_string()
    };
    match op {
        IrDataOp::StringLiteral(value) => js_string(value.as_str()),
        IrDataOp::IntLiteral(value) => format!("{value}"),
        IrDataOp::FloatLiteral(value) if value.is_nan() => "NaN".to_string(),
        IrDataOp::FloatLiteral(value) if value.is_infinite() => {
            format!("{}Infinity", if *value < 0.0 { "-" } else { "" })
        }
        IrDataOp::FloatLiteral(value) => format!("{value:?}"),
        IrDataOp::BoolLiteral(value) => format!("{value}"),
        IrDataOp::Array(elements) | IrDataOp::Tuple(elements) => {
            format!(
                "[{}]",
                join(elements.iter().map(|e| read(analysis, *e)), ", ")
            )
        }
        IrDataOp::Record(fields) => format!("({{{}}})", object_fields(fields)),
        IrDataOp::Enum(variant, fields) => {
            let variant = js_string(variant.as_str());
            match fields.is_empty() {
                true => format!("({{_tag: {variant}}})"),
                false => format!("({{_tag: {variant}, {}}})", object_fields(fields)),
            }
        }
        IrDataOp::OptionSome(value) => format!("({{_tag: \"Some\", value: {}}})", r(value)),
        IrDataOp::OptionNone => "({_tag: \"None\"})".to_string(),
        IrDataOp::StringConcat(parts) => {
            let parts: String = parts.iter().map(|part| format!(" + {}", r(part))).collect();
            format!("(\"\"{parts})")
        }
        IrDataOp::NumericAdd(NumericType::Int, a, b) => format!("(({} + {}) | 0)", r(a), r(b)),
        IrDataOp::NumericAdd(NumericType::Float, a, b) => format!("({} + {})", r(a), r(b)),
        IrDataOp::NumericSubtract(NumericType::Int, a, b) => {
            format!("(({} - {}) | 0)", r(a), r(b))
        }
        IrDataOp::NumericSubtract(NumericType::Float, a, b) => format!("({} - {})", r(a), r(b)),
        IrDataOp::NumericMultiply(NumericType::Int, a, b) => {
            format!("Math.imul({}, {})", r(a), r(b))
        }
        IrDataOp::NumericMultiply(NumericType::Float, a, b) => format!("({} * {})", r(a), r(b)),
        IrDataOp::NumericDivide(NumericType::Int, a, b) => {
            format!("$.intDivide({}, {})", r(a), r(b))
        }
        IrDataOp::NumericDivide(NumericType::Float, a, b) => format!("({} / {})", r(a), r(b)),
        IrDataOp::IntRemainder(a, b) => format!("$.intRemainder({}, {})", r(a), r(b)),
        IrDataOp::Equals(FlatDataType::String | FlatDataType::Bool | FlatDataType::Int, a, b) => {
            format!("({} === {})", r(a), r(b))
        }
        IrDataOp::Equals(_, a, b) => format!("$.equals({}, {})", r(a), r(b)),
        IrDataOp::LessThan(_, a, b) => format!("({} < {})", r(a), r(b)),
        IrDataOp::LessThanOrEqual(_, a, b) => format!("({} <= {})", r(a), r(b)),
        IrDataOp::ArrayFromRange(a, b) => format!("$.arrayFromRange({}, {})", r(a), r(b)),
        IrDataOp::ArrayFromRangeInclusive(a, b) => {
            format!("$.arrayFromRange({}, {} + 1)", r(a), r(b))
        }
        IrDataOp::NumericNegation(NumericType::Int, a) => format!("((-{}) | 0)", r(a)),
        IrDataOp::NumericNegation(NumericType::Float, a) => format!("(-{})", r(a)),
        IrDataOp::BoolNegation(a) => format!("(!{})", r(a)),
        IrDataOp::StringContains(a, b) => format!("{}.includes({})", r(a), r(b)),
        IrDataOp::ArrayLength(a) => format!("{}.length", r(a)),
        IrDataOp::ArrayIsEmpty(a) => format!("({}.length === 0)", r(a)),
        IrDataOp::ArrayGet(a, b) => format!("$.arrayGet({}, {})", r(a), r(b)),
        IrDataOp::ArrayConcat(a, b) => format!("{}.concat({})", r(a), r(b)),
        IrDataOp::ArraySlice(a, b, c) => format!(
            "{}.slice(Math.max({}, 0), Math.max({}, 0))",
            r(a),
            r(b),
            r(c)
        ),
        IrDataOp::ArrayEnumerate(a) => format!("{}.map((x, i) => [i, x])", r(a)),
        IrDataOp::IntToString(a) => format!("String({})", r(a)),
        IrDataOp::UrlFilter(a) => format!("$.urlFilter({})", r(a)),
        IrDataOp::StringEncodeUriComponent(a) => format!("$.encodeUriComponent({})", r(a)),
        IrDataOp::FloatToInt(a) => format!("$.floatToInt({})", r(a)),
        IrDataOp::IntToFloat(a) => r(a),
        IrDataOp::FieldAccess(a, field) => format!("{}[{}]", r(a), js_string(field.as_str())),
        IrDataOp::TupleIndex(a, index) => format!("{}[{index}]", r(a)),
    }
}

pub(super) fn js_string(text: &str) -> String {
    let mut out = String::from("\"");
    for c in text.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            c if (c as u32) < 0x20 || c == '\u{2028}' || c == '\u{2029}' => {
                out.push_str(&format!("\\u{:04x}", c as u32));
            }
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::document::CheapString;

    use crate::ir::browser::worker::Worker;
    use crate::ir::flat_program_generator::random_program_with_test_view;
    use crate::ir::flat_to_js::should_inline;
    use crate::ir::inline_function_calls;
    use crate::ir::optimize_flat;
    use crate::ir::quick_browser::{QuickBrowser, Usage};
    use crate::ir::runtime::EvalError;
    use crate::ir::runtime::page_runtime::PageRuntime;
    use crate::root_contained_file_path::RootContainedFilePath;
    use crate::session::Session;
    use crate::symbols::type_name::TypeName;
    use arbitrary::Unstructured;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use std::collections::{BTreeMap, BTreeSet, HashMap};
    use tabular::{Row, Table};

    const TYPED: &[&str] = &["", "A", "AB", "<b>", "a\"b'c", "line\nbreak\r"];

    const MAX_SEED_BYTES: u32 = 16_384;

    #[test]
    #[ignore = "needs chromium"]
    fn fuzz_emitted_js_follows_clicks_as_page_runtime() {
        let entry = EntrypointId::new(0);
        let mut worker = Worker::start();
        arbtest::arbtest(|u| {
            // Chosen before the Flat program, which may use up the bytes.
            let choices: [u8; 10] = u.arbitrary()?;
            let other_bytes: [u8; 256] = u.arbitrary()?;
            let other = random_program_with_test_view(&mut Unstructured::new(&other_bytes));
            let flat = random_program_with_test_view(u);
            let js = emit(&flat, &[("entry", entry)]);
            let mut runtime = match PageRuntime::open(&flat, entry, HashMap::new()) {
                Ok(runtime) => runtime,
                Err(
                    error @ (EvalError::PageNotFound { .. } | EvalError::MissingParameter { .. }),
                ) => {
                    panic!("the evaluator failed: {error}\n\nFlat:\n{flat}")
                }
                Err(_) => return Ok(()),
            };
            let context = || format!("Flat:\n{flat}\nJS:\n{js}");
            worker.mount(&flat, entry)
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| panic!("after mounting: {error}\n\n{}", context()));
            worker.load(&flat, entry, false)
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| panic!("after loading again: {error}\n\n{}", context()));
            worker.mount(&flat, entry)
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| {
                    panic!("after mounting in a second root: {error}\n\n{}", context())
                });
            let mut steps = Vec::new();
            for (position, choice) in choices.into_iter().enumerate() {
                if position == choices.len() / 2 {
                    runtime.reload();
                    worker.load(&flat, entry, true)
                        .and_then(|()| worker.check(&runtime))
                        .unwrap_or_else(|error| {
                            panic!(
                                "after events {steps:?} and a hot reload: {error}\n\n{}",
                                context()
                            )
                        });
                }
                let inputs: Vec<usize> = runtime.shown().iter().enumerate()
                    .filter(|(_, shown)| shown.text_input)
                    .map(|(index, _)| index)
                    .collect();
                if choice % 4 == 0 && !inputs.is_empty() {
                    let index = inputs[usize::from(choice / 4) % inputs.len()];
                    let label = runtime.shown()[index].label;
                    let text = TYPED[usize::from(choice / 16) % TYPED.len()];
                    steps.push(format!("e{label}"));
                    if worker.element_is_disabled(index) {
                        continue;
                    }
                    if runtime.type_into(label, text).is_err() {
                        break;
                    }
                    worker.type_into(index, text)
                        .and_then(|()| worker.check(&runtime))
                        .unwrap_or_else(|error| {
                            panic!("after events {steps:?}: {error}\n\n{}", context())
                        });
                    continue;
                }
                let intervals = runtime.interval_paths();
                if choice % 4 == 1 && !intervals.is_empty() {
                    let (label, path, var, _) = &intervals[usize::from(choice / 4) % intervals.len()];
                    steps.push(format!("i{label}"));
                    if runtime.tick(*label).is_err() {
                        break;
                    }
                    worker.tick(path, *var)
                        .and_then(|()| worker.check(&runtime))
                        .unwrap_or_else(|error| {
                            panic!("after events {steps:?}: {error}\n\n{}", context())
                        });
                    continue;
                }
                let clickable: Vec<usize> = runtime.shown().iter().enumerate()
                    .filter(|(_, shown)| shown.clickable || shown.checkbox)
                    .map(|(index, _)| index)
                    .collect();
                if clickable.is_empty() {
                    break;
                }
                let index = clickable[usize::from(choice) % clickable.len()];
                let label = runtime.shown()[index].label;
                steps.push(format!("e{label}"));
                if worker.element_is_disabled(index) {
                    continue;
                }
                if runtime.click(label).is_err() {
                    break;
                }
                worker.click(index)
                    .and_then(|()| worker.check(&runtime))
                    .unwrap_or_else(|error| {
                        panic!("after events {steps:?}: {error}\n\n{}", context())
                    });
            }
            runtime.reload();
            worker.load(&flat, entry, true)
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| {
                    panic!(
                        "after events {steps:?} and a hot reload: {error}\n\n{}",
                        context()
                    )
                });
            let reopened = PageRuntime::open(&flat, entry, HashMap::new())
                .expect("the evaluator opens the program again");
            worker.load(&flat, entry, false)
                .and_then(|()| worker.check(&reopened))
                .unwrap_or_else(|error| {
                    panic!(
                        "after events {steps:?} and loading again: {error}\n\n{}",
                        context()
                    )
                });
            if let Ok(other_runtime) = PageRuntime::open(&other, entry, HashMap::new()) {
                worker.load(&other, entry, false)
                    .and_then(|()| worker.check(&other_runtime))
                    .unwrap_or_else(|error| {
                        panic!(
                            "after events {steps:?} and loading another program: {error}\n\n{}\nOther Flat:\n{other}\nOther JS:\n{}",
                            context(),
                            emit(&other, &[("entry", entry)])
                        )
                    });
            }
            Ok(())
        })
        .size_max(MAX_SEED_BYTES);
    }

    fn typecheck(program: &FlatProgram) -> Result<(), String> {
        let dir = tempfile::TempDir::new().unwrap();
        let js = emit(program, &[("entry", EntrypointId::new(0))]);
        std::fs::write(
            dir.path().join(".flowconfig"),
            include_str!("../../../../../.flowconfig"),
        )
        .unwrap();
        for (name, source) in super::super::RUNTIME_MODULES {
            std::fs::write(dir.path().join(name), source).unwrap();
        }
        let (name, source) = super::super::PROBES_MODULE;
        std::fs::write(dir.path().join(name), source).unwrap();
        std::fs::write(dir.path().join("program.js"), js).unwrap();
        let flow_temp_dir = tempfile::TempDir::new().unwrap();
        let output = std::process::Command::new("flow")
            .args(["full-check", "--show-all-errors", "--temp-dir"])
            .arg(flow_temp_dir.path())
            .arg(dir.path())
            .output()
            .expect("flow runs");
        match output.status.success() {
            true => Ok(()),
            false => Err(String::from_utf8_lossy(&output.stdout).to_string()),
        }
    }

    #[test]
    #[ignore = "needs flow"]
    fn fuzz_emitted_js_typechecks() {
        arbtest::arbtest(|u| {
            let optimize: bool = u.arbitrary()?;
            let flat = random_program_with_test_view(u);
            let flat = if optimize { optimize_flat(flat) } else { flat };
            if let Err(errors) = typecheck(&flat) {
                let js = emit(&flat, &[("entry", EntrypointId::new(0))]);
                panic!("{errors}\noptimize: {optimize}\n\nFlat:\n{flat}\nJS:\n{js}");
            }
            Ok(())
        })
        .size_max(MAX_SEED_BYTES);
    }

    fn check(source: &str, expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let page = TypeName::new(CheapString::new("Test".to_string())).unwrap();
        let (program, pages) = session.compile_flat(Some(&page), None);
        let program = inline_function_calls(program, should_inline);
        let body = pages
            .iter()
            .find(|ir_page| ir_page.name == page)
            .expect("the program compiles the page")
            .body;
        let js = emit(&program, &[("body", body)]);
        expected.assert_eq(&format!("-- flat --\n{program}\n-- js --\n{js}"));
    }

    #[test]
    fn an_interval_passes_its_scope_site_period_and_handler() {
        check(
            indoc! {r#"
                state fn counter(step: Int) -> Int {
                  let (x, set_x) = state!(1);
                  interval!(1000, mut || set_x(|old| old + step));
                  x
                }

                page Test() {
                  state fn body() -> Html {
                    let (period, set_period) = state!(100);
                    let (on, set_on) = state!(false);
                    match on {
                      true => interval!(period, mut || set_period(|curr| curr * 2)),
                      false => (),
                    };
                    <button on:click={mut |_| set_on(|curr| !curr)}>
                      {counter(period).to_string()}
                    </button>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn counter@f0(
                  step@v30: Int,
                ) -> Int {
                  let v32: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v31: Int = 1
                    v31
                  }
                  let v33: Int = tuple_index(v32, 0)
                  let v34: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v32, 1)
                  let v35: Int = 1000
                  let v43: MutFn[Tuple[]] = l5[v30, v34]
                  let v44: Tuple[] = interval(v35, v43)
                  v33
                }
                lambda l0[](
                  v8: Int,
                ) -> Int {
                  let v9: Int = 2
                  let v10: Int = int_mul(v8, v9)
                  v10
                }
                mut lambda l1[
                  v13: MutFn[Fn[Int, Int], Tuple[]],
                ]() -> Tuple[] {
                  let v11: Fn[Int, Int] = l0[]
                  let v12: Tuple[] = v13(v11)
                  v12
                }
                lambda l2[](
                  v19: Bool,
                ) -> Bool {
                  let v20: Bool = bool_not(v19)
                  v20
                }
                mut lambda l3[
                  v23: MutFn[Fn[Bool, Bool], Tuple[]],
                ](
                  v18: ClickEvent,
                ) -> Tuple[] {
                  let v21: Fn[Bool, Bool] = l2[]
                  let v22: Tuple[] = v23(v21)
                  v22
                }
                lambda l4[
                  v38: Int,
                ](
                  v36: Int,
                ) -> Int {
                  let v37: Int = int_add(v36, v38)
                  v37
                }
                mut lambda l5[
                  v41: Int,
                  v42: MutFn[Fn[Int, Int], Tuple[]],
                ]() -> Tuple[] {
                  let v39: Fn[Int, Int] = l4[v41]
                  let v40: Tuple[] = v42(v39)
                  v40
                }
                state entrypoint body@e0() -> Html {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v0: Int = 100
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v1, 1)
                  let v5: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = cell {
                    let v4: Bool = false
                    v4
                  }
                  let v6: Bool = tuple_index(v5, 0)
                  let v7: MutFn[Fn[Bool, Bool], Tuple[]] = tuple_index(v5, 1)
                  let v17: Tuple[] = match v6 {
                    true => {
                      let v14: MutFn[Tuple[]] = l1[v3]
                      let v15: Tuple[] = interval(v2, v14)
                      v15
                    }
                    false => {
                      let v16: Tuple[] = ()
                      v16
                    }
                  }
                  let v24: MutFn[ClickEvent, Tuple[]] = l3[v7]
                  let v25: Int = f0(v2)
                  let v26: String = int_to_string(v25)
                  let v27: Html = escape(v26)
                  let v28: Html = concat(v27)
                  let v29: Html = element("button", {}, v28) on_click v24
                  v29
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                function f0(s /*: Scope */, v30 /*: Tracked<number> */) /*: Tracked<number> */ {
                  const v32 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 32, () => {
                    const v31 /*: number */ = 1;
                    return v31;
                  });
                  const v33 /*: Tracked<number> */ = $.memo(s, [v32], () => $.read(v32)[0]);
                  const v34 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v32)[1];
                  const v35 /*: number */ = 1000;
                  const v43 /*: Tracked<Fn<[], Readonly<[]>>> */ = $.memo(s, [v30], () => ((v41 /*: number */, v42 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => () /*: Readonly<[]> */ => {
                    const v39 /*: Fn<[number], number> */ = ((v38 /*: number */) => (v36 /*: number */) /*: number */ => {
                      const v37 /*: number */ = ((v36 + v38) | 0);
                      return v37;
                    })(v41);
                    const v40 /*: Readonly<[]> */ = v42(v39);
                    return v40;
                  })($.read(v30), v34));
                  $.interval(s, 44, v35, v43);
                  const v44 /*: Readonly<[]> */ = [];
                  return v33;
                }
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: number */ = 100;
                    return v0;
                  });
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v3 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v1)[1];
                  const v5 /*: Tracked<Readonly<[boolean, Fn<[Fn<[boolean], boolean>], Readonly<[]>>]>> */ = $.cell(s, 5, () => {
                    const v4 /*: boolean */ = false;
                    return v4;
                  });
                  const v6 /*: Tracked<boolean> */ = $.memo(s, [v5], () => $.read(v5)[0]);
                  const v7 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */ = $.read(v5)[1];
                  const v17a0 = (v17scope /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<Readonly<[]>> */ => {
                    const v14 /*: Fn<[], Readonly<[]>> */ = ((v13 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => () /*: Readonly<[]> */ => {
                      const v11 /*: Fn<[number], number> */ = (v8 /*: number */) /*: number */ => {
                        const v9 /*: number */ = 2;
                        const v10 /*: number */ = Math.imul(v8, v9);
                        return v10;
                      };
                      const v12 /*: Readonly<[]> */ = v13(v11);
                      return v12;
                    })(v3);
                    $.interval(v17scope, 15, v2, v14);
                    const v15 /*: Readonly<[]> */ = [];
                    return $.constant(v15);
                  };
                  const v17a1 = (v17scope /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<Readonly<[]>> */ => {
                    const v16 /*: Readonly<[]> */ = [];
                    return $.constant(v16);
                  };
                  const v17 /*: Tracked<Readonly<[]>> */ = $.match(s, 17, [v6], () => {
                    const v17s /*: boolean */ = $.read(v6);
                    return (
                      v17s ? $.arm(0, v17a0, []) :
                      $.arm(1, v17a1, [])
                    );
                  });
                  const v24 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = ((v23 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */) => (v18 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v21 /*: Fn<[boolean], boolean> */ = (v19 /*: boolean */) /*: boolean */ => {
                      const v20 /*: boolean */ = (!v19);
                      return v20;
                    };
                    const v22 /*: Readonly<[]> */ = v23(v21);
                    return v22;
                  })(v7);
                  const v25 /*: Tracked<number> */ = f0($.createCallScope(s, 25), v2);
                  const v26 /*: () => string */ = () => String($.read(v25));
                  const v29 /*: DomElement */ = t0();
                  $.onClick(v29, v24);
                  $.effect(s, [v25], (last /*: string | void */) => {
                    const next = v26();
                    if (next !== last) $.setText(v29, next);
                    return next;
                  });
                  return v29;
                }
            "#]],
        );
    }

    #[test]
    fn an_input_sets_its_checked_as_a_property() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let (done, set_done) = state!(false);
                    <div>
                      <input type="checkbox" checked={done} on:input={mut |event| set_done(|_| event.checked)}/>
                      <input type="checkbox" checked={true}/>
                      <input type="checkbox"/>
                    </div>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[
                  v8: InputEvent,
                ](
                  v6: Bool,
                ) -> Bool {
                  let v7: Bool = v8.checked
                  v7
                }
                mut lambda l1[
                  v11: MutFn[Fn[Bool, Bool], Tuple[]],
                ](
                  v5: InputEvent,
                ) -> Tuple[] {
                  let v9: Fn[Bool, Bool] = l0[v5]
                  let v10: Tuple[] = v11(v9)
                  v10
                }
                state entrypoint body@e0() -> Html {
                  let v1: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = cell {
                    let v0: Bool = false
                    v0
                  }
                  let v2: Bool = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Bool, Bool], Tuple[]] = tuple_index(v1, 1)
                  let v4: String = "checkbox"
                  let v12: MutFn[InputEvent, Tuple[]] = l1[v3]
                  let v13: Html = element("input", {type: v4}) checked v2 on_input v12
                  let v14: String = "checkbox"
                  let v15: Bool = true
                  let v16: Html = element("input", {type: v14}) checked v15
                  let v17: String = "checkbox"
                  let v18: Html = element("input", {type: v17})
                  let v19: Html = concat(v13, v16, v18)
                  let v20: Html = element("div", {}, v19)
                  v20
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_InputEvent = { readonly "value": string, readonly "checked": boolean }; */
                const t0 /*: () => DomElement */ = $.template(["div", [], [["input", ["type", "checkbox"], []], ["input", ["type", "checkbox"], []], ["input", ["type", "checkbox"], []]]]);
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[boolean, Fn<[Fn<[boolean], boolean>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: boolean */ = false;
                    return v0;
                  });
                  const v2 /*: () => boolean */ = () => $.read(v1)[0];
                  const v3 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */ = $.read(v1)[1];
                  const v4 /*: string */ = "checkbox";
                  const v12 /*: Fn<[T_InputEvent], Readonly<[]>> */ = ((v11 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */) => (v5 /*: T_InputEvent */) /*: Readonly<[]> */ => {
                    const v9 /*: Fn<[boolean], boolean> */ = ((v8 /*: T_InputEvent */) => (v6 /*: boolean */) /*: boolean */ => {
                      const v7 /*: boolean */ = v8["checked"];
                      return v7;
                    })(v5);
                    const v10 /*: Readonly<[]> */ = v11(v9);
                    return v10;
                  })(v3);
                  const v14 /*: string */ = "checkbox";
                  const v15 /*: boolean */ = true;
                  const v17 /*: string */ = "checkbox";
                  const v20 /*: DomElement */ = t0();
                  const v13 = v20.firstChild;
                  ASSERT(v13 instanceof Element, "a clone has the shape of its template");
                  const v16 = v13.nextSibling;
                  ASSERT(v16 instanceof Element, "a clone has the shape of its template");
                  $.effect(s, [v1], (last /*: boolean | void */) => {
                    const next = v2();
                    if (next !== last) v13.checked = next;
                    return next;
                  });
                  $.onInput(v13, v12);
                  v16.checked = v15;
                  return v20;
                }
            "#]],
        );
    }

    #[test]
    fn an_input_sets_its_value_as_a_property() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let (text, set_text) = state!("A");
                    <div>
                      <input value={text} on:input={mut |event| set_text(|_| event.value)}/>
                      <input value="B"/>
                      <input/>
                      <button on:click={mut |_| set_text(|_| "")}>clear</button>
                    </div>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[
                  v7: InputEvent,
                ](
                  v5: String,
                ) -> String {
                  let v6: String = v7.value
                  v6
                }
                mut lambda l1[
                  v10: MutFn[Fn[String, String], Tuple[]],
                ](
                  v4: InputEvent,
                ) -> Tuple[] {
                  let v8: Fn[String, String] = l0[v4]
                  let v9: Tuple[] = v10(v8)
                  v9
                }
                lambda l2[](
                  v17: String,
                ) -> String {
                  let v18: String = ""
                  v18
                }
                mut lambda l3[
                  v21: MutFn[Fn[String, String], Tuple[]],
                ](
                  v16: ClickEvent,
                ) -> Tuple[] {
                  let v19: Fn[String, String] = l2[]
                  let v20: Tuple[] = v21(v19)
                  v20
                }
                state entrypoint body@e0() -> Html {
                  let v1: Tuple[String, MutFn[Fn[String, String], Tuple[]]] = cell {
                    let v0: String = "A"
                    v0
                  }
                  let v2: String = tuple_index(v1, 0)
                  let v3: MutFn[Fn[String, String], Tuple[]] = tuple_index(v1, 1)
                  let v11: MutFn[InputEvent, Tuple[]] = l1[v3]
                  let v12: Html = element("input", {}) value v2 on_input v11
                  let v13: String = "B"
                  let v14: Html = element("input", {}) value v13
                  let v15: Html = element("input", {})
                  let v22: MutFn[ClickEvent, Tuple[]] = l3[v3]
                  let v23: Html = text("clear")
                  let v24: Html = concat(v23)
                  let v25: Html = element("button", {}, v24) on_click v22
                  let v26: Html = concat(v12, v14, v15, v25)
                  let v27: Html = element("div", {}, v26)
                  v27
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                /*:: type T_InputEvent = { readonly "value": string, readonly "checked": boolean }; */
                const t0 /*: () => DomElement */ = $.template(["div", [], [["input", [], []], ["input", [], []], ["input", [], []], ["button", [], ["clear"]]]]);
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[string, Fn<[Fn<[string], string>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: string */ = "A";
                    return v0;
                  });
                  const v2 /*: () => string */ = () => $.read(v1)[0];
                  const v3 /*: Fn<[Fn<[string], string>], Readonly<[]>> */ = $.read(v1)[1];
                  const v11 /*: Fn<[T_InputEvent], Readonly<[]>> */ = ((v10 /*: Fn<[Fn<[string], string>], Readonly<[]>> */) => (v4 /*: T_InputEvent */) /*: Readonly<[]> */ => {
                    const v8 /*: Fn<[string], string> */ = ((v7 /*: T_InputEvent */) => (v5 /*: string */) /*: string */ => {
                      const v6 /*: string */ = v7["value"];
                      return v6;
                    })(v4);
                    const v9 /*: Readonly<[]> */ = v10(v8);
                    return v9;
                  })(v3);
                  const v13 /*: string */ = "B";
                  const v22 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = ((v21 /*: Fn<[Fn<[string], string>], Readonly<[]>> */) => (v16 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v19 /*: Fn<[string], string> */ = (v17 /*: string */) /*: string */ => {
                      const v18 /*: string */ = "";
                      return v18;
                    };
                    const v20 /*: Readonly<[]> */ = v21(v19);
                    return v20;
                  })(v3);
                  const v27 /*: DomElement */ = t0();
                  const v12 = v27.firstChild;
                  ASSERT(v12 instanceof Element, "a clone has the shape of its template");
                  const v14 = v12.nextSibling;
                  ASSERT(v14 instanceof Element, "a clone has the shape of its template");
                  const v15 = v14.nextSibling;
                  ASSERT(v15 instanceof Element, "a clone has the shape of its template");
                  const v25 = v15.nextSibling;
                  ASSERT(v25 instanceof Element, "a clone has the shape of its template");
                  $.effect(s, [v1], (last /*: string | void */) => {
                    const next = v2();
                    if (next !== last) $.setValue(v12, next);
                    return next;
                  });
                  $.onInput(v12, v11);
                  $.setValue(v14, v13);
                  $.onClick(v25, v22);
                  return v27;
                }
            "#]],
        );
    }

    #[test]
    fn text() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <>hello</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0() -> Html {
                  let v0: Html = text("hello")
                  let v1: Html = concat(v0)
                  v1
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v0 /*: DomText */ = $.text("hello");
                  const v1 /*: Html */ = [v0];
                  return v1;
                }
            "#]],
        );
    }

    #[test]
    fn element_with_text() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <p>hello</p>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0() -> Html {
                  let v0: Html = text("hello")
                  let v1: Html = concat(v0)
                  let v2: Html = element("p", {}, v1)
                  v2
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["p", [], ["hello"]]);
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v2 /*: DomElement */ = t0();
                  return v2;
                }
            "#]],
        );
    }

    #[test]
    fn escaped_parameter() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  fn body() -> Html {
                    <>{name}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: Html = escape(v0)
                  let v2: Html = concat(v1)
                  v2
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function body(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v1 /*: DomText */ = $.text(v0);
                  const v2 /*: Html */ = [v1];
                  return v2;
                }
            "#]],
        );
    }

    #[test]
    fn escaped_int_literal() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <>{1.to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0() -> Html {
                  let v0: Int = 1
                  let v1: String = int_to_string(v0)
                  let v2: Html = escape(v1)
                  let v3: Html = concat(v2)
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v0 /*: number */ = 1;
                  const v1 /*: string */ = String(v0);
                  const v2 /*: DomText */ = $.text(v1);
                  const v3 /*: Html */ = [v2];
                  return v3;
                }
            "#]],
        );
    }

    #[test]
    fn concatenated_string() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  fn body() -> Html {
                    <>{"Hello, " + name}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: String = "Hello, "
                  let v2: String = string_concat(v1, v0)
                  let v3: Html = escape(v2)
                  let v4: Html = concat(v3)
                  v4
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function body(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v1 /*: string */ = "Hello, ";
                  const v2 /*: string */ = ("" + v1 + v0);
                  const v3 /*: DomText */ = $.text(v2);
                  const v4 /*: Html */ = [v3];
                  return v4;
                }
            "#]],
        );
    }

    #[test]
    fn svg_elements_are_marked_and_spell_attributes_as_the_dom_does() {
        check(
            indoc! {r#"
                page Test(d: String, length: String) {
                  fn body() -> Html {
                    <div CLASS="a">
                      <svg viewbox="0 0 10 10">
                        <path d={d} pathlength={length}/>
                      </svg>
                    </div>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  d@v0: String,
                  length@v1: String,
                ) -> Html {
                  let v2: String = "a"
                  let v3: String = "0 0 10 10"
                  let v4: Html = concat()
                  let v5: Html = element("path", {d: v0, pathlength: v1}, v4)
                  let v6: Html = concat(v5)
                  let v7: Html = element("svg", {viewbox: v3}, v6)
                  let v8: Html = concat(v7)
                  let v9: Html = element("div", {CLASS: v2}, v8)
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["div", ["class", "a"], [["svg", ["viewBox", "0 0 10 10"], [["path", [], [], true]], true]]]);
                export function body(s /*: Scope */, args /*: { "d": string, "length": string } */) /*: Html */ {
                  const v0 /*: string */ = args["d"];
                  const v1 /*: string */ = args["length"];
                  const v2 /*: string */ = "a";
                  const v3 /*: string */ = "0 0 10 10";
                  const v9 /*: DomElement */ = t0();
                  const v7 = v9.firstChild;
                  ASSERT(v7 instanceof Element, "a clone has the shape of its template");
                  const v5 = v7.firstChild;
                  ASSERT(v5 instanceof Element, "a clone has the shape of its template");
                  v5.setAttribute("d", v0);
                  v5.setAttribute("pathLength", v1);
                  return v9;
                }
            "#]],
        );
    }

    #[test]
    fn element_with_attributes() {
        check(
            indoc! {r#"
                page Test(title: String, disabled: Bool) {
                  fn body() -> Html {
                    <button class="link" title={title} disabled={disabled}>Home</button>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  title@v0: String,
                  disabled@v1: Bool,
                ) -> Html {
                  let v2: String = "link"
                  let v3: Html = text("Home")
                  let v4: Html = concat(v3)
                  let v5: Html = element("button", {class: v2, title: v0, disabled: v1}, v4)
                  v5
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["button", ["class", "link"], ["Home"]]);
                export function body(s /*: Scope */, args /*: { "title": string, "disabled": boolean } */) /*: Html */ {
                  const v0 /*: string */ = args["title"];
                  const v1 /*: boolean */ = args["disabled"];
                  const v2 /*: string */ = "link";
                  const v5 /*: DomElement */ = t0();
                  v5.setAttribute("title", v0);
                  v5.toggleAttribute("disabled", v1);
                  return v5;
                }
            "#]],
        );
    }

    #[test]
    fn call_to_render_function() {
        check(
            indoc! {r#"
                fn Greeting(name: String) -> Html {
                  <p>{name}</p>
                }

                page Test(name: String) {
                  fn body() -> Html {
                    <Greeting name={name}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Greeting@f0(
                  name@v2: String,
                ) -> Html {
                  let v3: Html = escape(v2)
                  let v4: Html = concat(v3)
                  let v5: Html = element("p", {}, v4)
                  v5
                }
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: Html = f0(v0)
                  v1
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["p", [], []]);
                function f0(s /*: Scope */, v2 /*: Tracked<string> */) /*: Html */ {
                  const v5 /*: DomElement */ = t0();
                  $.effect(s, [v2], () => { $.setText(v5, $.read(v2)); });
                  return v5;
                }
                export function body(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v1 /*: Html */ = f0($.createCallScope(s, 1), $.constant(v0));
                  return v1;
                }
            "#]],
        );
    }

    #[test]
    fn match_on_bool() {
        check(
            indoc! {r#"
                page Test(enabled: Bool) {
                  fn body() -> Html {
                    match enabled {
                      true => <>on</>,
                      false => <>off</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  enabled@v0: Bool,
                ) -> Html {
                  let v5: Html = match v0 {
                    true => {
                      let v1: Html = text("on")
                      let v2: Html = concat(v1)
                      v2
                    }
                    false => {
                      let v3: Html = text("off")
                      let v4: Html = concat(v3)
                      v4
                    }
                  }
                  v5
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function body(s /*: Scope */, args /*: { "enabled": boolean } */) /*: Html */ {
                  const v0 /*: boolean */ = args["enabled"];
                  const v5s /*: boolean */ = v0;
                  let v5 /*: Html */;
                  if (v5s) {
                    const v5scope /*: Scope */ = $.createArmScope(s, 5, 0);
                    const v1 /*: DomText */ = $.text("on");
                    const v2 /*: Html */ = [v1];
                    v5 = v2;
                  } else {
                    const v5scope /*: Scope */ = $.createArmScope(s, 5, 1);
                    const v3 /*: DomText */ = $.text("off");
                    const v4 /*: Html */ = [v3];
                    v5 = v4;
                  }
                  return v5;
                }
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_gives_data() {
        check(
            indoc! {r#"
                fn Label(enabled: Bool, name: String) -> Html {
                  let label = match enabled {
                    true => "on " + name,
                    false => "off",
                  };
                  <>{label}</>
                }

                page Test(enabled: Bool, name: String) {
                  fn body() -> Html {
                    <Label enabled={enabled} name={name}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Label@f0(
                  enabled@v3: Bool,
                  name@v4: String,
                ) -> Html {
                  let v8: String = match v3 {
                    true => {
                      let v5: String = "on "
                      let v6: String = string_concat(v5, v4)
                      v6
                    }
                    false => {
                      let v7: String = "off"
                      v7
                    }
                  }
                  let v9: Html = escape(v8)
                  let v10: Html = concat(v9)
                  v10
                }
                entrypoint body@e0(
                  enabled@v0: Bool,
                  name@v1: String,
                ) -> Html {
                  let v2: Html = f0(v0, v1)
                  v2
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v3 /*: Tracked<boolean> */, v4 /*: Tracked<string> */) /*: Html */ {
                  const v8 /*: Tracked<string> */ = $.memo(s, [v3, v4], () => {
                    const v8s /*: boolean */ = $.read(v3);
                    let v8 /*: string */;
                    if (v8s) {
                      const v5 /*: string */ = "on ";
                      const v6 /*: string */ = ("" + v5 + $.read(v4));
                      v8 = v6;
                    } else {
                      const v7 /*: string */ = "off";
                      v8 = v7;
                    }
                    return v8;
                  });
                  const v9 /*: DomText */ = $.text("");
                  $.effect(s, [v8], () => { v9.data = $.read(v8); });
                  const v10 /*: Html */ = [v9];
                  return v10;
                }
                export function body(s /*: Scope */, args /*: { "enabled": boolean, "name": string } */) /*: Html */ {
                  const v0 /*: boolean */ = args["enabled"];
                  const v1 /*: string */ = args["name"];
                  const v2 /*: Html */ = f0($.createCallScope(s, 2), $.constant(v0), $.constant(v1));
                  return v2;
                }
            "#]],
        );
    }

    #[test]
    fn memos_that_only_a_sink_reads_fold_into_it() {
        check(
            indoc! {r#"
                fn Row(enabled: Bool, name: String) -> Html {
                  let class = match enabled {
                    true => "danger",
                    false => "",
                  };
                  let disabled = !enabled;
                  let label = "item " + name;
                  let title = "about " + name;
                  <button class={class} disabled={disabled}><b>{title}</b>{label}</button>
                }

                page Test(enabled: Bool, name: String) {
                  fn body() -> Html {
                    <Row enabled={enabled} name={name}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Row@f0(
                  enabled@v3: Bool,
                  name@v4: String,
                ) -> Html {
                  let v7: String = match v3 {
                    true => {
                      let v5: String = "danger"
                      v5
                    }
                    false => {
                      let v6: String = ""
                      v6
                    }
                  }
                  let v8: Bool = bool_not(v3)
                  let v9: String = "item "
                  let v10: String = string_concat(v9, v4)
                  let v11: String = "about "
                  let v12: String = string_concat(v11, v4)
                  let v13: Html = escape(v12)
                  let v14: Html = concat(v13)
                  let v15: Html = element("b", {}, v14)
                  let v16: Html = escape(v10)
                  let v17: Html = concat(v15, v16)
                  let v18: Html = element("button", {class: v7, disabled: v8}, v17)
                  v18
                }
                entrypoint body@e0(
                  enabled@v0: Bool,
                  name@v1: String,
                ) -> Html {
                  let v2: Html = f0(v0, v1)
                  v2
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["button", [], [["b", [], []], ""]]);
                function f0(s /*: Scope */, v3 /*: Tracked<boolean> */, v4 /*: Tracked<string> */) /*: Html */ {
                  const v7 /*: () => string */ = () => {
                    const v7s /*: boolean */ = $.read(v3);
                    const v7 /*: string */ = (
                      v7s ? "danger" :
                      ""
                    );
                    return v7;
                  };
                  const v8 /*: () => boolean */ = () => (!$.read(v3));
                  const v9 /*: string */ = "item ";
                  const v10 /*: () => string */ = () => ("" + v9 + $.read(v4));
                  const v11 /*: string */ = "about ";
                  const v12 /*: () => string */ = () => ("" + v11 + $.read(v4));
                  const v18 /*: DomElement */ = t0();
                  const v15 = v18.firstChild;
                  ASSERT(v15 instanceof Element, "a clone has the shape of its template");
                  const v16 = v15.nextSibling;
                  ASSERT(v16 instanceof Text, "a clone has the shape of its template");
                  $.effect(s, [v3], (last /*: string | void */) => {
                    const next = v7();
                    if (next !== last) v18.setAttribute("class", next);
                    return next;
                  });
                  $.effect(s, [v3], (last /*: boolean | void */) => {
                    const next = v8();
                    if (next !== last) v18.toggleAttribute("disabled", next);
                    return next;
                  });
                  $.effect(s, [v4], (last /*: string | void */) => {
                    const next = v12();
                    if (next !== last) $.setText(v15, next);
                    return next;
                  });
                  $.effect(s, [v4], (last /*: string | void */) => {
                    const next = v10();
                    if (next !== last) v16.data = next;
                    return next;
                  });
                  return v18;
                }
                export function body(s /*: Scope */, args /*: { "enabled": boolean, "name": string } */) /*: Html */ {
                  const v0 /*: boolean */ = args["enabled"];
                  const v1 /*: string */ = args["name"];
                  const v2 /*: Html */ = f0($.createCallScope(s, 2), $.constant(v0), $.constant(v1));
                  return v2;
                }
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_applies_a_render_closure_it_binds() {
        check(
            indoc! {r#"
                state fn Count(count: Option[StateFn[Int]]) -> Html {
                  let n = match count {
                    Some(f) => f(),
                    None => 0,
                  };
                  <>{n.to_string()}</>
                }

                page Test() {
                  fn body() -> Html {
                    <Count count={Some(state || 1)}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn Count@f0(
                  count@v4: Option[StateFn[Int]],
                ) -> Html {
                  let v8: Int = match v4 {
                    Some(v5: StateFn[Int]) => {
                      let v6: Int = v5()
                      v6
                    }
                    None => {
                      let v7: Int = 0
                      v7
                    }
                  }
                  let v9: String = int_to_string(v8)
                  let v10: Html = escape(v9)
                  let v11: Html = concat(v10)
                  v11
                }
                state lambda l0[]() -> Int {
                  let v0: Int = 1
                  v0
                }
                entrypoint body@e0() -> Html {
                  let v1: StateFn[Int] = l0[]
                  let v2: Option[StateFn[Int]] = Some(v1)
                  let v3: Html = f0(v2)
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v4 /*: Tracked<Option<RenderFn<[], Tracked<number>>>> */) /*: Html */ {
                  const v8a0 = (v8scope /*: Scope */, [v5] /*: Readonly<[Tracked<RenderFn<[], Tracked<number>>>]> */) /*: Tracked<number> */ => {
                    const v6 /*: Tracked<number> */ = $.apply(v8scope, 6, v5);
                    return v6;
                  };
                  const v8a1 = (v8scope /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<number> */ => {
                    const v7 /*: number */ = 0;
                    return $.constant(v7);
                  };
                  const v8 /*: Tracked<number> */ = $.match(s, 8, [v4], () => {
                    const v8s /*: Option<RenderFn<[], Tracked<number>>> */ = $.read(v4);
                    return (
                      v8s._tag === "None" ? $.arm(1, v8a1, []) :
                      $.arm(0, v8a0, [v8s.value])
                    );
                  });
                  const v9 /*: Tracked<string> */ = $.memo(s, [v8], () => String($.read(v8)));
                  const v10 /*: DomText */ = $.text("");
                  $.effect(s, [v9], () => { v10.data = $.read(v9); });
                  const v11 /*: Html */ = [v10];
                  return v11;
                }
                function l0(s /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<number> */ {
                  const v0 /*: number */ = 1;
                  return $.constant(v0);
                }
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: RenderFn<[], Tracked<number>> */ = $.renderFn(0, l0, []);
                  const v2 /*: Option<RenderFn<[], Tracked<number>>> */ = ({_tag: "Some", value: v1});
                  const v3 /*: Html */ = f0($.createCallScope(s, 3), $.constant(v2));
                  return v3;
                }
            "#]],
        );
    }

    #[test]
    fn keyed_loop_whose_key_captures_a_tracked_value() {
        check(
            indoc! {r#"
                page Test(prefix: String, items: Array[String]) {
                  fn body() -> Html {
                    <ul>
                      {for item in items key prefix + item {
                        <li>{item}</li>
                      }}
                    </ul>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[
                  v4: String,
                ](
                  v2: String,
                ) -> String {
                  let v3: String = string_concat(v4, v2)
                  v3
                }
                entrypoint body@e0(
                  prefix@v0: String,
                  items@v1: Array[String],
                ) -> Html {
                  let v5: Fn[String, String] = l0[v0]
                  let v10: Html = for v6: String in v1 key v5 {
                    let v7: Html = escape(v6)
                    let v8: Html = concat(v7)
                    let v9: Html = element("li", {}, v8)
                    v9
                  }
                  let v11: Html = concat(v10)
                  let v12: Html = element("ul", {}, v11)
                  v12
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], []]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                export function body(s /*: Scope */, args /*: { "prefix": string, "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: string */ = args["prefix"];
                  const v1 /*: ReadonlyArray<string> */ = args["items"];
                  const v5 /*: Fn<[string], string> */ = ((v4 /*: string */) => (v2 /*: string */) /*: string */ => {
                    const v3 /*: string */ = ("" + v4 + v2);
                    return v3;
                  })(v0);
                  const v10 /*: Html */ = $.each(s, 10, v1, v5, (v10scope, v6) => {
                    const v9 /*: DomElement */ = t1();
                    v9.textContent = v6;
                    return v9;
                  });
                  const v12 /*: DomElement */ = t0();
                  $.fill(v12, v10);
                  return v12;
                }
            "#]],
        );
    }

    #[test]
    fn keyed_loop_whose_items_are_their_own_keys() {
        check(
            indoc! {r#"
                fn Items(ids: Array[Int]) -> Html {
                  <ul>
                    {for id in ids key id {
                      <li>{id.to_string()}</li>
                    }}
                  </ul>
                }

                page Test(ids: Array[Int]) {
                  fn body() -> Html {
                    <Items ids={ids}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Items@f0(
                  ids@v2: Array[Int],
                ) -> Html {
                  let v4: Fn[Int, Int] = l0[]
                  let v10: Html = for v5: Int in v2 key v4 {
                    let v6: String = int_to_string(v5)
                    let v7: Html = escape(v6)
                    let v8: Html = concat(v7)
                    let v9: Html = element("li", {}, v8)
                    v9
                  }
                  let v11: Html = concat(v10)
                  let v12: Html = element("ul", {}, v11)
                  v12
                }
                lambda l0[](
                  v3: Int,
                ) -> Int {
                  v3
                }
                entrypoint body@e0(
                  ids@v0: Array[Int],
                ) -> Html {
                  let v1: Html = f0(v0)
                  v1
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], []]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v2 /*: Tracked<ReadonlyArray<number>> */) /*: Html */ {
                  const v4 /*: Fn<[number], number> */ = (v3 /*: number */) /*: number */ => {
                    return v3;
                  };
                  const v10 /*: Html */ = $.loopHtml(s, 10, v2, $.constant(v4), (v10scope, v5s) => {
                    const v5 /*: number */ = $.read(v5s);
                    const v6 /*: string */ = String(v5);
                    const v9 /*: DomElement */ = t1();
                    v9.textContent = v6;
                    return v9;
                  });
                  const v12 /*: DomElement */ = t0();
                  $.fill(v12, v10);
                  return v12;
                }
                export function body(s /*: Scope */, args /*: { "ids": ReadonlyArray<number> } */) /*: Html */ {
                  const v0 /*: ReadonlyArray<number> */ = args["ids"];
                  const v1 /*: Html */ = f0($.createCallScope(s, 1), $.constant(v0));
                  return v1;
                }
            "#]],
        );
    }

    #[test]
    fn template_of_an_element_with_mixed_children() {
        check(
            indoc! {r#"
                state fn Panel(title: String, open: Bool, name: String, items: Array[String]) -> Html {
                  <details title={title} open={open}>
                    <h1>Items</h1>
                    <p>{1.to_string()} of {name}</p>
                    {for item in items {
                      <li>{item}</li>
                    }}
                    <button on:click={mut |_| ()}>go</button>
                  </details>
                }

                page Test(title: String, open: Bool, name: String, items: Array[String]) {
                  fn body() -> Html {
                    <Panel title={title} open={open} name={name} items={items}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn Panel@f0(
                  title@v5: String,
                  open@v6: Bool,
                  name@v7: String,
                  items@v8: Array[String],
                ) -> Html {
                  let v9: Html = text("Items")
                  let v10: Html = concat(v9)
                  let v11: Html = element("h1", {}, v10)
                  let v12: Int = 1
                  let v13: String = int_to_string(v12)
                  let v14: Html = escape(v13)
                  let v15: Html = text(" of ")
                  let v16: Html = escape(v7)
                  let v17: Html = concat(v14, v15, v16)
                  let v18: Html = element("p", {}, v17)
                  let v23: Html = for v19: String in v8 {
                    let v20: Html = escape(v19)
                    let v21: Html = concat(v20)
                    let v22: Html = element("li", {}, v21)
                    v22
                  }
                  let v26: MutFn[ClickEvent, Tuple[]] = l0[]
                  let v27: Html = text("go")
                  let v28: Html = concat(v27)
                  let v29: Html = element("button", {}, v28) on_click v26
                  let v30: Html = concat(v11, v18, v23, v29)
                  let v31: Html = element("details", {title: v5, open: v6}, v30)
                  v31
                }
                mut lambda l0[](
                  v24: ClickEvent,
                ) -> Tuple[] {
                  let v25: Tuple[] = ()
                  v25
                }
                entrypoint body@e0(
                  title@v0: String,
                  open@v1: Bool,
                  name@v2: String,
                  items@v3: Array[String],
                ) -> Html {
                  let v4: Html = f0(v0, v1, v2, v3)
                  v4
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["details", [], [["h1", [], ["Items"]], ["p", [], ["", " of ", ""]], null, null, ["button", [], ["go"]]]]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v5 /*: Tracked<string> */, v6 /*: Tracked<boolean> */, v7 /*: Tracked<string> */, v8 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v12 /*: number */ = 1;
                  const v13 /*: string */ = String(v12);
                  const v23 /*: Html */ = $.loopHtml(s, 23, v8, null, (v23scope, v19) => {
                    const v22 /*: DomElement */ = t1();
                    $.effect(v23scope, [v19], () => { $.setText(v22, $.read(v19)); });
                    return v22;
                  });
                  const v26 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = (v24 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v25 /*: Readonly<[]> */ = [];
                    return v25;
                  };
                  const v31 /*: DomElement */ = t0();
                  const v11 = v31.firstChild;
                  ASSERT(v11 instanceof Element, "a clone has the shape of its template");
                  const v18 = v11.nextSibling;
                  ASSERT(v18 instanceof Element, "a clone has the shape of its template");
                  const v14 = v18.firstChild;
                  ASSERT(v14 instanceof Text, "a clone has the shape of its template");
                  const v15 = v14.nextSibling;
                  ASSERT(v15 instanceof Text, "a clone has the shape of its template");
                  const v16 = v15.nextSibling;
                  ASSERT(v16 instanceof Text, "a clone has the shape of its template");
                  const v31n7 = v18.nextSibling;
                  ASSERT(v31n7 instanceof Comment, "a clone has the shape of its template");
                  const v31n8 = v31n7.nextSibling;
                  ASSERT(v31n8 instanceof Comment, "a clone has the shape of its template");
                  const v29 = v31n8.nextSibling;
                  ASSERT(v29 instanceof Element, "a clone has the shape of its template");
                  $.effect(s, [v5], () => { v31.setAttribute("title", $.read(v5)); });
                  $.effect(s, [v6], () => { v31.toggleAttribute("open", $.read(v6)); });
                  v14.data = v13;
                  $.effect(s, [v7], () => { v16.data = $.read(v7); });
                  $.insert(v31, v31n7, v31n8, v23);
                  $.onClick(v29, v26);
                  return v31;
                }
                export function body(s /*: Scope */, args /*: { "title": string, "open": boolean, "name": string, "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: string */ = args["title"];
                  const v1 /*: boolean */ = args["open"];
                  const v2 /*: string */ = args["name"];
                  const v3 /*: ReadonlyArray<string> */ = args["items"];
                  const v4 /*: Html */ = f0($.createCallScope(s, 4), $.constant(v0), $.constant(v1), $.constant(v2), $.constant(v3));
                  return v4;
                }
            "#]],
        );
    }

    #[test]
    fn filter_in_render_code_recomputes_on_what_its_body_reads() {
        check(
            indoc! {r#"
                page Test(items: Array[Int]) {
                  state fn body() -> Html {
                    let (min, _) = state!(1);
                    <>{items.filter(|n| min < n).len().to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state entrypoint body@e0(
                  items@v0: Array[Int],
                ) -> Html {
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v1: Int = 1
                    v1
                  }
                  let v3: Int = tuple_index(v2, 0)
                  let v6: Array[Int] = array_filter v4: Int in v0 {
                    let v5: Bool = int_lt(v3, v4)
                    v5
                  }
                  let v7: Int = array_length(v6)
                  let v8: String = int_to_string(v7)
                  let v9: Html = escape(v8)
                  let v10: Html = concat(v9)
                  v10
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function body(s /*: Scope */, args /*: { "items": ReadonlyArray<number> } */) /*: Html */ {
                  const v0 /*: ReadonlyArray<number> */ = args["items"];
                  const v2 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 2, () => {
                    const v1 /*: number */ = 1;
                    return v1;
                  });
                  const v3 /*: Tracked<number> */ = $.memo(s, [v2], () => $.read(v2)[0]);
                  const v6 /*: Tracked<ReadonlyArray<number>> */ = $.memo(s, [v3], () => v0.filter((v4 /*: number */) /*: boolean */ => {
                    const v5 /*: boolean */ = ($.read(v3) < v4);
                    return v5;
                  }));
                  const v7 /*: Tracked<number> */ = $.memo(s, [v6], () => $.read(v6).length);
                  const v8 /*: Tracked<string> */ = $.memo(s, [v7], () => String($.read(v7)));
                  const v9 /*: DomText */ = $.text("");
                  $.effect(s, [v8], () => { v9.data = $.read(v8); });
                  const v10 /*: Html */ = [v9];
                  return v10;
                }
            "#]],
        );
    }

    #[test]
    fn loop_over_array() {
        check(
            indoc! {r#"
                page Test(items: Array[String]) {
                  fn body() -> Html {
                    <ul>
                      {for item in items {
                        <li>{item}</li>
                      }}
                    </ul>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v5: Html = for v1: String in v0 {
                    let v2: Html = escape(v1)
                    let v3: Html = concat(v2)
                    let v4: Html = element("li", {}, v3)
                    v4
                  }
                  let v6: Html = concat(v5)
                  let v7: Html = element("ul", {}, v6)
                  v7
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], []]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                export function body(s /*: Scope */, args /*: { "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: ReadonlyArray<string> */ = args["items"];
                  const v5 /*: Html */ = $.each(s, 5, v0, null, (v5scope, v1) => {
                    const v4 /*: DomElement */ = t1();
                    v4.textContent = v1;
                    return v4;
                  });
                  const v7 /*: DomElement */ = t0();
                  $.fill(v7, v5);
                  return v7;
                }
            "#]],
        );
    }

    #[test]
    fn counter() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let counter = state!(0);
                    let (count, _) = counter;
                    <button on:click={mut |_| {
                      let (_, set_count) = counter;
                      set_count(|n| n + 1)
                    }}>
                      {count.to_string()}
                    </button>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[](
                  v5: Int,
                ) -> Int {
                  let v6: Int = 1
                  let v7: Int = int_add(v5, v6)
                  v7
                }
                mut lambda l1[
                  v10: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ](
                  v3: ClickEvent,
                ) -> Tuple[] {
                  let v4: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v10, 1)
                  let v8: Fn[Int, Int] = l0[]
                  let v9: Tuple[] = v4(v8)
                  v9
                }
                state entrypoint body@e0() -> Html {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v11: MutFn[ClickEvent, Tuple[]] = l1[v1]
                  let v12: String = int_to_string(v2)
                  let v13: Html = escape(v12)
                  let v14: Html = concat(v13)
                  let v15: Html = element("button", {}, v14) on_click v11
                  v15
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: number */ = 0;
                    return v0;
                  });
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v11 /*: Tracked<Fn<[T_ClickEvent], Readonly<[]>>> */ = $.memo(s, [v1], () => ((v10 /*: Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]> */) => (v3 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v4 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = v10[1];
                    const v8 /*: Fn<[number], number> */ = (v5 /*: number */) /*: number */ => {
                      const v6 /*: number */ = 1;
                      const v7 /*: number */ = ((v5 + v6) | 0);
                      return v7;
                    };
                    const v9 /*: Readonly<[]> */ = v4(v8);
                    return v9;
                  })($.read(v1)));
                  const v12 /*: () => string */ = () => String($.read(v2));
                  const v15 /*: DomElement */ = t0();
                  $.onClick(v15, v11);
                  $.effect(s, [v2], (last /*: string | void */) => {
                    const next = v12();
                    if (next !== last) $.setText(v15, next);
                    return next;
                  });
                  return v15;
                }
            "#]],
        );
    }

    #[test]
    fn counter_whose_handler_captures_the_setter() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let (count, set_count) = state!(0);
                    <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[](
                  v5: Int,
                ) -> Int {
                  let v6: Int = 1
                  let v7: Int = int_add(v5, v6)
                  v7
                }
                mut lambda l1[
                  v10: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v4: ClickEvent,
                ) -> Tuple[] {
                  let v8: Fn[Int, Int] = l0[]
                  let v9: Tuple[] = v10(v8)
                  v9
                }
                state entrypoint body@e0() -> Html {
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v1, 1)
                  let v11: MutFn[ClickEvent, Tuple[]] = l1[v3]
                  let v12: String = int_to_string(v2)
                  let v13: Html = escape(v12)
                  let v14: Html = concat(v13)
                  let v15: Html = element("button", {}, v14) on_click v11
                  v15
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                export function body(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: number */ = 0;
                    return v0;
                  });
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v3 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v1)[1];
                  const v11 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = ((v10 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v4 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v8 /*: Fn<[number], number> */ = (v5 /*: number */) /*: number */ => {
                      const v6 /*: number */ = 1;
                      const v7 /*: number */ = ((v5 + v6) | 0);
                      return v7;
                    };
                    const v9 /*: Readonly<[]> */ = v10(v8);
                    return v9;
                  })(v3);
                  const v12 /*: () => string */ = () => String($.read(v2));
                  const v15 /*: DomElement */ = t0();
                  $.onClick(v15, v11);
                  $.effect(s, [v2], (last /*: string | void */) => {
                    const next = v12();
                    if (next !== last) $.setText(v15, next);
                    return next;
                  });
                  return v15;
                }
            "#]],
        );
    }

    #[test]
    fn render_lambda_with_a_capture() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  fn body() -> Html {
                    let greet = || <b>{name}</b>;
                    <>{greet()}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[
                  v4: String,
                ]() -> Html {
                  let v1: Html = escape(v4)
                  let v2: Html = concat(v1)
                  let v3: Html = element("b", {}, v2)
                  v3
                }
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v5: Fn[Html] = l0[v0]
                  let v6: Html = v5()
                  let v7: Html = concat(v6)
                  v7
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["b", [], []]);
                function l0(s /*: Scope */, [v4] /*: Readonly<[Tracked<string>]> */) /*: Html */ {
                  const v3 /*: DomElement */ = t0();
                  $.effect(s, [v4], () => { $.setText(v3, $.read(v4)); });
                  return v3;
                }
                export function body(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v5 /*: RenderFn<[], Html> */ = $.renderFn(0, l0, [v0]);
                  const v6 /*: Html */ = $.applyHtml(s, 6, $.constant(v5));
                  const v7 /*: Html */ = [v6];
                  return v7;
                }
            "#]],
        );
    }

    #[test]
    fn pure_function_that_chooses_html_by_a_match() {
        check(
            indoc! {r#"
                fn choose(enabled: Bool, yes: Html, no: Html) -> Html {
                  match enabled {
                    true => yes,
                    false => no,
                  }
                }

                page Test(enabled: Bool) {
                  fn body() -> Html {
                    <>{choose(enabled, <>yes</>, <>no</>)}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn choose@f0(
                  enabled@v7: Bool,
                  yes@v8: Html,
                  no@v9: Html,
                ) -> Html {
                  let v10: Html = match v7 {
                    true => {
                      v8
                    }
                    false => {
                      v9
                    }
                  }
                  v10
                }
                entrypoint body@e0(
                  enabled@v0: Bool,
                ) -> Html {
                  let v1: Html = text("yes")
                  let v2: Html = concat(v1)
                  let v3: Html = text("no")
                  let v4: Html = concat(v3)
                  let v5: Html = f0(v0, v2, v4)
                  let v6: Html = concat(v5)
                  v6
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v7 /*: Tracked<boolean> */, v8 /*: Html */, v9 /*: Html */) /*: Html */ {
                  const v10a0 = (v10scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    return v8;
                  };
                  const v10a1 = (v10scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    return v9;
                  };
                  const v10 /*: Html */ = $.matchHtml(s, 10, [v7], () => {
                    const v10s /*: boolean */ = $.read(v7);
                    return (
                      v10s ? $.arm(0, v10a0, []) :
                      $.arm(1, v10a1, [])
                    );
                  });
                  return v10;
                }
                export function body(s /*: Scope */, args /*: { "enabled": boolean } */) /*: Html */ {
                  const v0 /*: boolean */ = args["enabled"];
                  const v1 /*: DomText */ = $.text("yes");
                  const v2 /*: Html */ = [v1];
                  const v3 /*: DomText */ = $.text("no");
                  const v4 /*: Html */ = [v3];
                  const v5 /*: Html */ = f0($.createCallScope(s, 5), $.constant(v0), v2, v4);
                  const v6 /*: Html */ = [v5];
                  return v6;
                }
            "#]],
        );
    }

    #[test]
    fn matches_on_a_field_that_two_variants_have() {
        check(
            indoc! {r#"
                enum Item {
                  A {value: Bool},
                  B {value: Option[Int]},
                }

                fn count(item: Item) -> Int {
                  match item {
                    Item::A {value: true} => 1,
                    Item::A {value: false} => 0,
                    Item::B {value: Some(n)} => n,
                    Item::B {value: None} => 0,
                  }
                }

                page Test(item: Item) {
                  fn body() -> Html {
                    match item {
                      Item::A {value: true} => <>A</>,
                      Item::B {value: Some(_)} => <>B</>,
                      _ => <>{count(item).to_string()}</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  item@v0: Item,
                ) -> Html {
                  let v9: Html = match v0 {
                    Item::A {value: true} => {
                      let v1: Html = text("A")
                      let v2: Html = concat(v1)
                      v2
                    }
                    Item::B {value: Some(_)} => {
                      let v3: Html = text("B")
                      let v4: Html = concat(v3)
                      v4
                    }
                    _ => {
                      let v20: Int = match v0 {
                        Item::A {value: true} => {
                          let v16: Int = 1
                          v16
                        }
                        Item::A {value: false} => {
                          let v17: Int = 0
                          v17
                        }
                        Item::B {value: Some(v18: Int)} => {
                          v18
                        }
                        Item::B {value: None} => {
                          let v19: Int = 0
                          v19
                        }
                      }
                      let v6: String = int_to_string(v20)
                      let v7: Html = escape(v6)
                      let v8: Html = concat(v7)
                      v8
                    }
                  }
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_Item = { readonly _tag: "A", readonly "value": boolean } | { readonly _tag: "B", readonly "value": Option<number> }; */
                export function body(s /*: Scope */, args /*: { "item": T_Item } */) /*: Html */ {
                  const v0 /*: T_Item */ = args["item"];
                  const v9a0 = () /*: Html */ => {
                    const v9scope /*: Scope */ = $.createArmScope(s, 9, 0);
                    const v1 /*: DomText */ = $.text("A");
                    const v2 /*: Html */ = [v1];
                    return v2;
                  };
                  const v9a1 = () /*: Html */ => {
                    const v9scope /*: Scope */ = $.createArmScope(s, 9, 1);
                    const v3 /*: DomText */ = $.text("B");
                    const v4 /*: Html */ = [v3];
                    return v4;
                  };
                  const v9a2 = () /*: Html */ => {
                    const v9scope /*: Scope */ = $.createArmScope(s, 9, 2);
                    const v20 /*: number */ = (
                      v0._tag === "A" ? (
                        v0["value"] ? 1 :
                        0
                      ) :
                      v0["value"]._tag === "None" ? 0 :
                      v0["value"].value
                    );
                    const v6 /*: string */ = String(v20);
                    const v7 /*: DomText */ = $.text(v6);
                    const v8 /*: Html */ = [v7];
                    return v8;
                  };
                  const v9 /*: Html */ = (
                    v0._tag === "A" ? (
                      v0["value"] ? v9a0() :
                      v9a2()
                    ) :
                    v0["value"]._tag === "None" ? v9a2() :
                    v9a1()
                  );
                  return v9;
                }
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_binds_inside_a_field_it_tests() {
        check(
            indoc! {r#"
                enum Item {
                  A {value: Bool},
                  B {value: Option[Int]},
                }

                page Test(item: Item) {
                  fn body() -> Html {
                    match item {
                      Item::A {value: true} => <>A</>,
                      Item::B {value: Some(n)} => <>{n.to_string()}</>,
                      _ => <>other</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  item@v0: Item,
                ) -> Html {
                  let v9: Html = match v0 {
                    Item::A {value: true} => {
                      let v1: Html = text("A")
                      let v2: Html = concat(v1)
                      v2
                    }
                    Item::B {value: Some(v3: Int)} => {
                      let v4: String = int_to_string(v3)
                      let v5: Html = escape(v4)
                      let v6: Html = concat(v5)
                      v6
                    }
                    _ => {
                      let v7: Html = text("other")
                      let v8: Html = concat(v7)
                      v8
                    }
                  }
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_Item = { readonly _tag: "A", readonly "value": boolean } | { readonly _tag: "B", readonly "value": Option<number> }; */
                export function body(s /*: Scope */, args /*: { "item": T_Item } */) /*: Html */ {
                  const v0 /*: T_Item */ = args["item"];
                  const v9a0 = () /*: Html */ => {
                    const v9scope /*: Scope */ = $.createArmScope(s, 9, 0);
                    const v1 /*: DomText */ = $.text("A");
                    const v2 /*: Html */ = [v1];
                    return v2;
                  };
                  const v9a1 = (v3 /*: number */) /*: Html */ => {
                    const v9scope /*: Scope */ = $.createArmScope(s, 9, 1);
                    const v4 /*: string */ = String(v3);
                    const v5 /*: DomText */ = $.text(v4);
                    const v6 /*: Html */ = [v5];
                    return v6;
                  };
                  const v9a2 = () /*: Html */ => {
                    const v9scope /*: Scope */ = $.createArmScope(s, 9, 2);
                    const v7 /*: DomText */ = $.text("other");
                    const v8 /*: Html */ = [v7];
                    return v8;
                  };
                  const v9 /*: Html */ = (
                    v0._tag === "A" ? (
                      v0["value"] ? v9a0() :
                      v9a2()
                    ) :
                    v0["value"]._tag === "None" ? v9a2() :
                    v9a1(v0["value"].value)
                  );
                  return v9;
                }
            "#]],
        );
    }

    #[test]
    fn is_some_and_is_none_of_static_options() {
        check(
            indoc! {r#"
                page Test(a: Option[Int], b: Option[String], c: Option[Int]) {
                  fn body() -> Html {
                    <>
                      <input disabled={a.is_none()}/>
                      <input disabled={b.is_none()}/>
                      <input disabled={c.is_some()}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  a@v0: Option[Int],
                  b@v1: Option[String],
                  c@v2: Option[Int],
                ) -> Html {
                  let v24: Bool = match v0 {
                    Some(_) => {
                      let v22: Bool = false
                      v22
                    }
                    None => {
                      let v23: Bool = true
                      v23
                    }
                  }
                  let v4: Html = element("input", {disabled: v24})
                  let v27: Bool = match v1 {
                    Some(_) => {
                      let v25: Bool = false
                      v25
                    }
                    None => {
                      let v26: Bool = true
                      v26
                    }
                  }
                  let v6: Html = element("input", {disabled: v27})
                  let v30: Bool = match v2 {
                    Some(_) => {
                      let v28: Bool = true
                      v28
                    }
                    None => {
                      let v29: Bool = false
                      v29
                    }
                  }
                  let v8: Html = element("input", {disabled: v30})
                  let v9: Html = concat(v4, v6, v8)
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["input", [], []]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                export function body(s /*: Scope */, args /*: { "a": Option<number>, "b": Option<string>, "c": Option<number> } */) /*: Html */ {
                  const v0 /*: Option<number> */ = args["a"];
                  const v1 /*: Option<string> */ = args["b"];
                  const v2 /*: Option<number> */ = args["c"];
                  const v24 /*: boolean */ = v0._tag === "None";
                  const v4 /*: DomElement */ = t0();
                  v4.toggleAttribute("disabled", v24);
                  const v27 /*: boolean */ = v1._tag === "None";
                  const v6 /*: DomElement */ = t1();
                  v6.toggleAttribute("disabled", v27);
                  const v30 /*: boolean */ = v2._tag === "Some";
                  const v8 /*: DomElement */ = t2();
                  v8.toggleAttribute("disabled", v30);
                  const v9 /*: Html */ = [v4, v6, v8];
                  return v9;
                }
            "#]],
        );
    }

    #[test]
    fn is_empty_of_static_arrays() {
        check(
            indoc! {r#"
                page Test(a: Array[String], b: Array[Int]) {
                  fn body() -> Html {
                    <>
                      <input disabled={a.is_empty()}/>
                      <input disabled={b.is_empty()}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  a@v0: Array[String],
                  b@v1: Array[Int],
                ) -> Html {
                  let v2: Bool = array_is_empty(v0)
                  let v3: Html = element("input", {disabled: v2})
                  let v4: Bool = array_is_empty(v1)
                  let v5: Html = element("input", {disabled: v4})
                  let v6: Html = concat(v3, v5)
                  v6
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["input", [], []]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                export function body(s /*: Scope */, args /*: { "a": ReadonlyArray<string>, "b": ReadonlyArray<number> } */) /*: Html */ {
                  const v0 /*: ReadonlyArray<string> */ = args["a"];
                  const v1 /*: ReadonlyArray<number> */ = args["b"];
                  const v2 /*: boolean */ = (v0.length === 0);
                  const v3 /*: DomElement */ = t0();
                  v3.toggleAttribute("disabled", v2);
                  const v4 /*: boolean */ = (v1.length === 0);
                  const v5 /*: DomElement */ = t1();
                  v5.toggleAttribute("disabled", v4);
                  const v6 /*: Html */ = [v3, v5];
                  return v6;
                }
            "#]],
        );
    }

    #[test]
    fn unwrap_or_of_static_options() {
        check(
            indoc! {r#"
                page Test(a: Option[String], b: Option[Int], n: Int) {
                  fn body() -> Html {
                    <>
                      <p>{a.unwrap_or("none")}</p>
                      <p>{a.unwrap_or("item " + n.to_string())}</p>
                      <p>{b.unwrap_or(n * 2).to_string()}</p>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  a@v0: Option[String],
                  b@v1: Option[Int],
                  n@v2: Int,
                ) -> Html {
                  let v3: String = "none"
                  let v32: String = match v0 {
                    Some(v31: String) => {
                      v31
                    }
                    None => {
                      v3
                    }
                  }
                  let v5: Html = escape(v32)
                  let v6: Html = concat(v5)
                  let v7: Html = element("p", {}, v6)
                  let v8: String = "item "
                  let v9: String = int_to_string(v2)
                  let v10: String = string_concat(v8, v9)
                  let v34: String = match v0 {
                    Some(v33: String) => {
                      v33
                    }
                    None => {
                      v10
                    }
                  }
                  let v12: Html = escape(v34)
                  let v13: Html = concat(v12)
                  let v14: Html = element("p", {}, v13)
                  let v15: Int = 2
                  let v16: Int = int_mul(v2, v15)
                  let v36: Int = match v1 {
                    Some(v35: Int) => {
                      v35
                    }
                    None => {
                      v16
                    }
                  }
                  let v18: String = int_to_string(v36)
                  let v19: Html = escape(v18)
                  let v20: Html = concat(v19)
                  let v21: Html = element("p", {}, v20)
                  let v22: Html = concat(v7, v14, v21)
                  v22
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["p", [], []]);
                const t1 /*: () => DomElement */ = $.template(["p", [], []]);
                const t2 /*: () => DomElement */ = $.template(["p", [], []]);
                export function body(s /*: Scope */, args /*: { "a": Option<string>, "b": Option<number>, "n": number } */) /*: Html */ {
                  const v0 /*: Option<string> */ = args["a"];
                  const v1 /*: Option<number> */ = args["b"];
                  const v2 /*: number */ = args["n"];
                  const v3 /*: string */ = "none";
                  const v32 /*: string */ = (
                    v0._tag === "None" ? v3 :
                    v0.value
                  );
                  const v7 /*: DomElement */ = t0();
                  v7.textContent = v32;
                  const v8 /*: string */ = "item ";
                  const v9 /*: string */ = String(v2);
                  const v10 /*: string */ = ("" + v8 + v9);
                  const v34 /*: string */ = (
                    v0._tag === "None" ? v10 :
                    v0.value
                  );
                  const v14 /*: DomElement */ = t1();
                  v14.textContent = v34;
                  const v15 /*: number */ = 2;
                  const v16 /*: number */ = Math.imul(v2, v15);
                  const v36 /*: number */ = (
                    v1._tag === "None" ? v16 :
                    v1.value
                  );
                  const v18 /*: string */ = String(v36);
                  const v21 /*: DomElement */ = t2();
                  v21.textContent = v18;
                  const v22 /*: Html */ = [v7, v14, v21];
                  return v22;
                }
            "#]],
        );
    }

    #[test]
    fn prelude_methods_of_tracked_values() {
        check(
            indoc! {r#"
                page Test(items: Array[String]) {
                  state fn body() -> Html {
                    let (count, set_count) = state!(0);
                    let picked = items.get(count);
                    <>
                      <button on:click={mut |_| set_count(|n| n + 1)}>next</button>
                      <input disabled={items.slice(count, 3).is_empty()}/>
                      <input disabled={picked.is_some()}/>
                      <input disabled={picked.is_none()}/>
                      <p>{picked.unwrap_or("none")}</p>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[](
                  v7: Int,
                ) -> Int {
                  let v8: Int = 1
                  let v9: Int = int_add(v7, v8)
                  v9
                }
                mut lambda l1[
                  v12: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v6: ClickEvent,
                ) -> Tuple[] {
                  let v10: Fn[Int, Int] = l0[]
                  let v11: Tuple[] = v12(v10)
                  v11
                }
                state entrypoint body@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v1: Int = 0
                    v1
                  }
                  let v3: Int = tuple_index(v2, 0)
                  let v4: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v2, 1)
                  let v5: Option[String] = array_get(v0, v3)
                  let v13: MutFn[ClickEvent, Tuple[]] = l1[v4]
                  let v14: Html = text("next")
                  let v15: Html = concat(v14)
                  let v16: Html = element("button", {}, v15) on_click v13
                  let v17: Int = 3
                  let v18: Array[String] = array_slice(v0, v3, v17)
                  let v19: Bool = array_is_empty(v18)
                  let v20: Html = element("input", {disabled: v19})
                  let v45: Bool = match v5 {
                    Some(_) => {
                      let v43: Bool = true
                      v43
                    }
                    None => {
                      let v44: Bool = false
                      v44
                    }
                  }
                  let v22: Html = element("input", {disabled: v45})
                  let v48: Bool = match v5 {
                    Some(_) => {
                      let v46: Bool = false
                      v46
                    }
                    None => {
                      let v47: Bool = true
                      v47
                    }
                  }
                  let v24: Html = element("input", {disabled: v48})
                  let v25: String = "none"
                  let v50: String = match v5 {
                    Some(v49: String) => {
                      v49
                    }
                    None => {
                      v25
                    }
                  }
                  let v27: Html = escape(v50)
                  let v28: Html = concat(v27)
                  let v29: Html = element("p", {}, v28)
                  let v30: Html = concat(v16, v20, v22, v24, v29)
                  v30
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], ["next"]]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                const t3 /*: () => DomElement */ = $.template(["input", [], []]);
                const t4 /*: () => DomElement */ = $.template(["p", [], []]);
                export function body(s /*: Scope */, args /*: { "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: ReadonlyArray<string> */ = args["items"];
                  const v2 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 2, () => {
                    const v1 /*: number */ = 0;
                    return v1;
                  });
                  const v3 /*: Tracked<number> */ = $.memo(s, [v2], () => $.read(v2)[0]);
                  const v4 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v2)[1];
                  const v5 /*: Tracked<Option<string>> */ = $.memo(s, [v3], () => $.arrayGet(v0, $.read(v3)));
                  const v13 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = ((v12 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v6 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v10 /*: Fn<[number], number> */ = (v7 /*: number */) /*: number */ => {
                      const v8 /*: number */ = 1;
                      const v9 /*: number */ = ((v7 + v8) | 0);
                      return v9;
                    };
                    const v11 /*: Readonly<[]> */ = v12(v10);
                    return v11;
                  })(v4);
                  const v16 /*: DomElement */ = t0();
                  $.onClick(v16, v13);
                  const v17 /*: number */ = 3;
                  const v18 /*: Tracked<ReadonlyArray<string>> */ = $.memo(s, [v3], () => v0.slice(Math.max($.read(v3), 0), Math.max(v17, 0)));
                  const v19 /*: () => boolean */ = () => ($.read(v18).length === 0);
                  const v20 /*: DomElement */ = t1();
                  $.effect(s, [v18], (last /*: boolean | void */) => {
                    const next = v19();
                    if (next !== last) v20.toggleAttribute("disabled", next);
                    return next;
                  });
                  const v45 /*: () => boolean */ = () => {
                    const v45s /*: Option<string> */ = $.read(v5);
                    const v45 /*: boolean */ = v45s._tag === "Some";
                    return v45;
                  };
                  const v22 /*: DomElement */ = t2();
                  $.effect(s, [v5], (last /*: boolean | void */) => {
                    const next = v45();
                    if (next !== last) v22.toggleAttribute("disabled", next);
                    return next;
                  });
                  const v48 /*: () => boolean */ = () => {
                    const v48s /*: Option<string> */ = $.read(v5);
                    const v48 /*: boolean */ = v48s._tag === "None";
                    return v48;
                  };
                  const v24 /*: DomElement */ = t3();
                  $.effect(s, [v5], (last /*: boolean | void */) => {
                    const next = v48();
                    if (next !== last) v24.toggleAttribute("disabled", next);
                    return next;
                  });
                  const v25 /*: string */ = "none";
                  const v50 /*: () => string */ = () => {
                    const v50s /*: Option<string> */ = $.read(v5);
                    const v50 /*: string */ = (
                      v50s._tag === "None" ? v25 :
                      v50s.value
                    );
                    return v50;
                  };
                  const v29 /*: DomElement */ = t4();
                  $.effect(s, [v5], (last /*: string | void */) => {
                    const next = v50();
                    if (next !== last) $.setText(v29, next);
                    return next;
                  });
                  const v30 /*: Html */ = [v16, v20, v22, v24, v29];
                  return v30;
                }
            "#]],
        );
    }

    #[test]
    fn match_with_literal_arms_in_render_code() {
        check(
            indoc! {r#"
                page Test(a: Option[String], items: Array[String]) {
                  state fn body() -> Html {
                    let (count, set_count) = state!(0);
                    let picked = items.get(count);
                    <>
                      <button on:click={mut |_| set_count(|n| n + 1)}>next</button>
                      <input disabled={match a {Some(_) => false, None => true}}/>
                      <input disabled={match picked {Some(_) => false, None => true}}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                lambda l0[](
                  v8: Int,
                ) -> Int {
                  let v9: Int = 1
                  let v10: Int = int_add(v8, v9)
                  v10
                }
                mut lambda l1[
                  v13: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v7: ClickEvent,
                ) -> Tuple[] {
                  let v11: Fn[Int, Int] = l0[]
                  let v12: Tuple[] = v13(v11)
                  v12
                }
                state entrypoint body@e0(
                  a@v0: Option[String],
                  items@v1: Array[String],
                ) -> Html {
                  let v3: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v2: Int = 0
                    v2
                  }
                  let v4: Int = tuple_index(v3, 0)
                  let v5: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v3, 1)
                  let v6: Option[String] = array_get(v1, v4)
                  let v14: MutFn[ClickEvent, Tuple[]] = l1[v5]
                  let v15: Html = text("next")
                  let v16: Html = concat(v15)
                  let v17: Html = element("button", {}, v16) on_click v14
                  let v20: Bool = match v0 {
                    Some(_) => {
                      let v18: Bool = false
                      v18
                    }
                    None => {
                      let v19: Bool = true
                      v19
                    }
                  }
                  let v21: Html = element("input", {disabled: v20})
                  let v24: Bool = match v6 {
                    Some(_) => {
                      let v22: Bool = false
                      v22
                    }
                    None => {
                      let v23: Bool = true
                      v23
                    }
                  }
                  let v25: Html = element("input", {disabled: v24})
                  let v26: Html = concat(v17, v21, v25)
                  v26
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], ["next"]]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                export function body(s /*: Scope */, args /*: { "a": Option<string>, "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: Option<string> */ = args["a"];
                  const v1 /*: ReadonlyArray<string> */ = args["items"];
                  const v3 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 3, () => {
                    const v2 /*: number */ = 0;
                    return v2;
                  });
                  const v4 /*: Tracked<number> */ = $.memo(s, [v3], () => $.read(v3)[0]);
                  const v5 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v3)[1];
                  const v6 /*: Tracked<Option<string>> */ = $.memo(s, [v4], () => $.arrayGet(v1, $.read(v4)));
                  const v14 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = ((v13 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v7 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v11 /*: Fn<[number], number> */ = (v8 /*: number */) /*: number */ => {
                      const v9 /*: number */ = 1;
                      const v10 /*: number */ = ((v8 + v9) | 0);
                      return v10;
                    };
                    const v12 /*: Readonly<[]> */ = v13(v11);
                    return v12;
                  })(v5);
                  const v17 /*: DomElement */ = t0();
                  $.onClick(v17, v14);
                  const v20 /*: boolean */ = v0._tag === "None";
                  const v21 /*: DomElement */ = t1();
                  v21.toggleAttribute("disabled", v20);
                  const v24 /*: () => boolean */ = () => {
                    const v24s /*: Option<string> */ = $.read(v6);
                    const v24 /*: boolean */ = v24s._tag === "None";
                    return v24;
                  };
                  const v25 /*: DomElement */ = t2();
                  $.effect(s, [v6], (last /*: boolean | void */) => {
                    const next = v24();
                    if (next !== last) v25.toggleAttribute("disabled", next);
                    return next;
                  });
                  const v26 /*: Html */ = [v17, v21, v25];
                  return v26;
                }
            "#]],
        );
    }

    #[test]
    fn call_to_a_small_pure_function_in_render_code() {
        check(
            indoc! {r#"
                fn is_even(n: Int) -> Bool {
                  n % 2 == 0
                }

                page Test(a: Int) {
                  state fn body() -> Html {
                    let (count, set_count) = state!(0);
                    <>
                      <button on:click={mut |_| set_count(|n| n + 1)}>next</button>
                      <input disabled={is_even(a)}/>
                      <input disabled={is_even(count)}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn is_even@f0(
                  n@v21: Int,
                ) -> Bool {
                  let v22: Int = 2
                  let v23: Int = int_rem(v21, v22)
                  let v24: Int = 0
                  let v25: Bool = int_eq(v23, v24)
                  v25
                }
                lambda l0[](
                  v6: Int,
                ) -> Int {
                  let v7: Int = 1
                  let v8: Int = int_add(v6, v7)
                  v8
                }
                mut lambda l1[
                  v11: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v5: ClickEvent,
                ) -> Tuple[] {
                  let v9: Fn[Int, Int] = l0[]
                  let v10: Tuple[] = v11(v9)
                  v10
                }
                state entrypoint body@e0(
                  a@v0: Int,
                ) -> Html {
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = cell {
                    let v1: Int = 0
                    v1
                  }
                  let v3: Int = tuple_index(v2, 0)
                  let v4: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v2, 1)
                  let v12: MutFn[ClickEvent, Tuple[]] = l1[v4]
                  let v13: Html = text("next")
                  let v14: Html = concat(v13)
                  let v15: Html = element("button", {}, v14) on_click v12
                  let v16: Bool = f0(v0)
                  let v17: Html = element("input", {disabled: v16})
                  let v18: Bool = f0(v3)
                  let v19: Html = element("input", {disabled: v18})
                  let v20: Html = concat(v15, v17, v19)
                  v20
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_ClickEvent = { readonly "shift": boolean, readonly "ctrl": boolean, readonly "alt": boolean, readonly "meta": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], ["next"]]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                function f0(v21 /*: number */) /*: boolean */ {
                  const v22 /*: number */ = 2;
                  const v23 /*: number */ = $.intRemainder(v21, v22);
                  const v24 /*: number */ = 0;
                  const v25 /*: boolean */ = (v23 === v24);
                  return v25;
                }
                export function body(s /*: Scope */, args /*: { "a": number } */) /*: Html */ {
                  const v0 /*: number */ = args["a"];
                  const v2 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 2, () => {
                    const v1 /*: number */ = 0;
                    return v1;
                  });
                  const v3 /*: Tracked<number> */ = $.memo(s, [v2], () => $.read(v2)[0]);
                  const v4 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v2)[1];
                  const v12 /*: Fn<[T_ClickEvent], Readonly<[]>> */ = ((v11 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v5 /*: T_ClickEvent */) /*: Readonly<[]> */ => {
                    const v9 /*: Fn<[number], number> */ = (v6 /*: number */) /*: number */ => {
                      const v7 /*: number */ = 1;
                      const v8 /*: number */ = ((v6 + v7) | 0);
                      return v8;
                    };
                    const v10 /*: Readonly<[]> */ = v11(v9);
                    return v10;
                  })(v4);
                  const v15 /*: DomElement */ = t0();
                  $.onClick(v15, v12);
                  const v16 /*: boolean */ = f0(v0);
                  const v17 /*: DomElement */ = t1();
                  v17.toggleAttribute("disabled", v16);
                  const v18 /*: () => boolean */ = () => f0($.read(v3));
                  const v19 /*: DomElement */ = t2();
                  $.effect(s, [v3], (last /*: boolean | void */) => {
                    const next = v18();
                    if (next !== last) v19.toggleAttribute("disabled", next);
                    return next;
                  });
                  const v20 /*: Html */ = [v15, v17, v19];
                  return v20;
                }
            "#]],
        );
    }

    fn check_costs(source: &str, clicks: &[(&str, &str, usize)], expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let page = TypeName::new(CheapString::new("Test".to_string())).unwrap();
        let (program, pages) = session.compile_flat(Some(&page), None);
        let program = inline_function_calls(program, should_inline);
        let body = pages
            .iter()
            .find(|ir_page| ir_page.name == page)
            .expect("the program compiles the page")
            .body;
        let js = emit(&program, &[("body", body)]);
        let browser = QuickBrowser::new();
        let mut table = Table::new("{:<}  {:>}  {:>}  {:>}  {:>}  {:>}  {:>}  {:>}");
        table.add_row(Row::from_cells([
            "step",
            "alloc",
            "alloc_byte",
            "realloc",
            "live_alloc",
            "live_byte",
            "live_obj",
            "live_arr",
        ]));
        let mut counted: Vec<(String, BTreeMap<String, i64>)> = Vec::new();
        let mut show = |step: &str, usage: Usage| {
            counted.push((step.to_string(), browser.take_counts()));
            let Usage {
                allocations,
                allocated_bytes,
                reallocations,
                live_allocations,
                live_bytes,
                live_objects,
                live_arrays,
            } = usage;
            table.add_row(
                Row::new()
                    .with_cell(step)
                    .with_cell(allocations)
                    .with_cell(allocated_bytes)
                    .with_cell(reallocations)
                    .with_cell(format!("{live_allocations:+}"))
                    .with_cell(format!("{live_bytes:+}"))
                    .with_cell(format!("{live_objects:+}"))
                    .with_cell(format!("{live_arrays:+}")),
            );
        };
        browser.load(&js);
        browser.take_counts();
        show("mount", browser.mount());
        for (name, tag, index) in clicks {
            browser.eval::<()>(&format!("fakeDom.target({tag:?}, {index})"));
            show(name, browser.measure("fakeDom.click()"));
        }
        let mut groups: BTreeMap<&str, BTreeSet<&str>> = BTreeMap::new();
        for name in counted.iter().flat_map(|(_, counts)| counts.keys()) {
            let (prefix, rest) = name.split_once(' ').unwrap_or((name, ""));
            groups.entry(prefix).or_default().insert(rest);
        }
        let mut out = table.to_string();
        for (prefix, names) in groups {
            let columns: Vec<&str> = std::iter::once("{:<}")
                .chain(std::iter::repeat_n("{:>}", names.len()))
                .collect();
            let mut counts = Table::new(&columns.join("  "));
            counts.add_row(
                names
                    .iter()
                    .fold(Row::new().with_cell(prefix), |row, name| {
                        row.with_cell(name)
                    }),
            );
            for (step, step_counts) in &counted {
                counts.add_row(names.iter().fold(Row::new().with_cell(step), |row, name| {
                    let name = format!("{prefix} {name}");
                    row.with_cell(step_counts.get(name.trim_end()).copied().unwrap_or(0))
                }));
            }
            out.push_str(&format!("\n{counts}"));
        }
        expected.assert_eq(&out);
    }

    #[test]
    fn costs_of_rows() {
        check_costs(
            indoc! {r#"
                record Row {
                  id: Int,
                  label: String,
                }

                record Store {
                  rows: Array[Row],
                  next_id: Int,
                }

                fn build(next_id: Int, count: Int) -> Array[Row] {
                  (next_id..next_id + count).map(|id| Row {id: id, label: "item " + id.to_string()})
                }

                fn swap(rows: Array[Row], a: Int, b: Int) -> Array[Row] {
                  rows.enumerate().map(|p| match p {
                    (i, row) => match i == a {
                      true => rows.get(b).unwrap_or(row),
                      false => match i == b {
                        true => rows.get(a).unwrap_or(row),
                        false => row,
                      },
                    },
                  })
                }

                page Test {
                  state fn body() -> Html {
                    let (store, set_store) = state!(Store {rows: [], next_id: 1});
                    let (selected, set_selected) = state!(0);
                    let create_10 = mut |_: ClickEvent| set_store(|s| Store {rows: build(s.next_id, 10), next_id: s.next_id + 10});
                    let create_1000 = mut |_: ClickEvent| set_store(|s| Store {rows: build(s.next_id, 1000), next_id: s.next_id + 1000});
                    let append_10 = mut |_: ClickEvent| set_store(|s| Store {rows: s.rows.concat(build(s.next_id, 10)), next_id: s.next_id + 10});
                    let update = mut |_: ClickEvent| set_store(|s| Store {
                      ...s,
                      rows: s.rows.enumerate().map(|p| match p {
                        (i, row) => match i == 0 {
                          true => Row {...row, label: row.label + " !!!"},
                          false => row,
                        },
                      }),
                    });
                    let keep = mut |_: ClickEvent| set_store(|s| s);
                    let clear = mut |_: ClickEvent| set_store(|s| Store {...s, rows: []});
                    let swap_rows = mut |_: ClickEvent| set_store(|s| Store {...s, rows: swap(s.rows, 1, s.rows.len() - 2)});

                    <div>
                      <button on:click={create_10}>create 10</button>
                      <button on:click={create_1000}>create 1000</button>
                      <button on:click={append_10}>append 10</button>
                      <button on:click={update}>update</button>
                      <button on:click={clear}>clear</button>
                      <button on:click={swap_rows}>swap</button>
                      <button on:click={keep}>keep</button>
                      <table>
                        <tbody>
                          {for row in store.rows key row.id {
                            <tr class={match selected == row.id {true => "danger", false => ""}}>
                              <td class="col-md-1">{row.id.to_string()}</td>
                              <td class="col-md-4">
                                <a on:click={mut |_| set_selected(|_| row.id)}>
                                  {row.label}
                                </a>
                              </td>
                              <td class="col-md-1">
                                <a on:click={mut |_| set_store(|s| Store {...s, rows: s.rows.filter(|r| r.id != row.id)})}>
                                  <span class="glyphicon glyphicon-remove" aria-hidden="true"></span>
                                </a>
                              </td>
                              <td class="col-md-6"></td>
                            </tr>
                          }}
                        </tbody>
                      </table>
                    </div>
                  }
                }
            "#},
            &[
                ("create 10 rows", "button", 0),
                ("replace 10 rows", "button", 0),
                ("select 2nd row", "a", 2),
                ("update 1st row", "button", 3),
                ("set same store", "button", 6),
                ("swap 2nd and 2nd-last", "button", 5),
                ("remove 4th row", "a", 7),
                ("append 10 rows", "button", 2),
                ("clear", "button", 4),
                ("create 1000 rows", "button", 1),
                ("replace 1000 rows", "button", 1),
                ("select 2nd row", "a", 2),
                ("update 1st row", "button", 3),
                ("set same store", "button", 6),
                ("swap 2nd and 2nd-last", "button", 5),
                ("remove 4th row", "a", 7),
                ("append 10 rows", "button", 2),
                ("clear", "button", 4),
            ],
            expect![[r#"
                step                    alloc  alloc_byte  realloc  live_alloc  live_byte  live_obj  live_arr
                mount                     477       33640      284        +295     +21184      +106       +25
                create 10 rows           2988      195955     1379       +1905    +126152      +641      +210
                replace 10 rows          2910      189749     1323        +326     +20088      +113       +50
                select 2nd row             60        3765       26          +5       +432        +1        +0
                update 1st row            210       11857       79          +2       +128        +1        +0
                set same store             43        2549       21          +0         +0        +0        +0
                swap 2nd and 2nd-last     211       11421       78          +0         +0        +0        +0
                remove 4th row            172        9565       65        -502     -31424      -171       -71
                append 10 rows           2988      193925     1360       +1842    +121128      +621      +210
                clear                      74        4541       21       -3506    -230528     -1179      -399
                create 1000 rows       283015    18504491   127122     +184005  +12130632    +62000    +21000
                replace 1000 rows      283084    18510917   127109      +32000   +1973504    +11000     +5000
                select 2nd row             60        3765       40          +5     +17104        +1        +0
                update 1st row           9117      471063      185          +0         +0        +0        +0
                set same store             43        2549       21          +0         +0        +0        +0
                swap 2nd and 2nd-last    9121      470781      185          +0         +0        +0        +0
                remove 4th row           6110      350021      167      -32184   -1955512    -11062     -5021
                append 10 rows           8936      534921     1450       +1840    +120640      +620      +210
                clear                      74        4541       21     -185666  -12215472    -62559    -21189

                computation            created  disposed  marked  queued   run
                mount                        7         0       0       0     6
                create 10 rows              80         0       5       2    66
                replace 10 rows             80        80       5       2    65
                select 2nd row               0         0      22      10    14
                update 1st row               0         0      11       5     8
                set same store               0         0       0       0     0
                swap 2nd and 2nd-last        0         0       5       2     5
                remove 4th row               0         8       5       2     6
                append 10 rows              80         0       5       2    65
                clear                        0       152       5       2     5
                create 1000 rows          8000         0       5       2  6005
                replace 1000 rows         8000      8000       5       2  6005
                select 2nd row               0         0    2002    1000  1004
                update 1st row               0         0      11       5     8
                set same store               0         0       0       0     0
                swap 2nd and 2nd-last        0         0       5       2     5
                remove 4th row               0         8       5       2     6
                append 10 rows              80         0       5       2    65
                clear                        0      8072       5       2     5

                dom_create             clone_node  create_comment  create_element  create_text_node
                mount                           1               2              10                 7
                create 10 rows                 10               0               8                 0
                replace 10 rows                10               0               0                 0
                select 2nd row                  0               0               0                 0
                update 1st row                  0               0               0                 0
                set same store                  0               0               0                 0
                swap 2nd and 2nd-last           0               0               0                 0
                remove 4th row                  0               0               0                 0
                append 10 rows                 10               0               0                 0
                clear                           0               0               0                 0
                create 1000 rows             1000               0               0                 0
                replace 1000 rows            1000               0               0                 0
                select 2nd row                  0               0               0                 0
                update 1st row                  0               0               0                 0
                set same store                  0               0               0                 0
                swap 2nd and 2nd-last           0               0               0                 0
                remove 4th row                  0               0               0                 0
                append 10 rows                 10               0               0                 0
                clear                           0               0               0                 0

                dom_read               first_child  next_sibling  parent_node
                mount                            2             8            0
                create 10 rows                  52            20            2
                replace 10 rows                 52            30            2
                select 2nd row                   0             0            6
                update 1st row                   3            21            2
                set same store                   0             0            2
                swap 2nd and 2nd-last            2            23            2
                remove 4th row                   2            20            6
                append 10 rows                  52            39            2
                clear                            2             0            2
                create 1000 rows              5002          2000            2
                replace 1000 rows             5002          3000            2
                select 2nd row                   0             0            6
                update 1st row                   3          2001            2
                set same store                   0             0            2
                swap 2nd and 2nd-last            2          2003            2
                remove 4th row                   2          2000            6
                append 10 rows                  52          2019            2
                clear                            2             0            2

                dom_write              append_child  data  insert_before  remove_child  set_attr  text_content
                mount                            18     0              1             0         0             0
                create 10 rows                    7     0             10             0        16            20
                replace 10 rows                   0     0             10             0        10            21
                select 2nd row                    0     0              0             0         1             0
                update 1st row                    0     1              0             0         0             0
                set same store                    0     0              0             0         0             0
                swap 2nd and 2nd-last             0     0              2             0         0             0
                remove 4th row                    0     0              0             1         0             0
                append 10 rows                    0     0             10             0        10            20
                clear                             0     0              0             0         0             1
                create 1000 rows                  0     0           1000             0      1000          2000
                replace 1000 rows                 0     0           1000             0      1000          2001
                select 2nd row                    0     0              0             0         1             0
                update 1st row                    0     1              0             0         0             0
                set same store                    0     0              0             0         0             0
                swap 2nd and 2nd-last             0     0              2             0         0             0
                remove 4th row                    0     0              0             1         0             0
                append 10 rows                    0     0             10             0        10            20
                clear                             0     0              0             0         0             1

                loop                   item_created  item_disposed  item_reused
                mount                             0              0            0
                create 10 rows                   10              0            0
                replace 10 rows                  10             10            0
                select 2nd row                    0              0            0
                update 1st row                    0              0           10
                set same store                    0              0            0
                swap 2nd and 2nd-last             0              0           10
                remove 4th row                    0              1            9
                append 10 rows                   10              0            9
                clear                             0             19            0
                create 1000 rows               1000              0            0
                replace 1000 rows              1000           1000            0
                select 2nd row                    0              0            0
                update 1st row                    0              0         1000
                set same store                    0              0            0
                swap 2nd and 2nd-last             0              0         1000
                remove 4th row                    0              1          999
                append 10 rows                   10              0          999
                clear                             0           1009            0

                observers              added  compacted
                mount                      8          0
                create 10 rows            90          0
                replace 10 rows           90         50
                select 2nd row             0          0
                update 1st row             0          0
                set same store             0          0
                swap 2nd and 2nd-last      0          0
                remove 4th row             0          6
                append 10 rows            90          0
                clear                      0         99
                create 1000 rows        9000          0
                replace 1000 rows       9000       5000
                select 2nd row             0          0
                update 1st row             0          0
                set same store             0          0
                swap 2nd and 2nd-last      0          0
                remove 4th row             0          6
                append 10 rows            90          0
                clear                      0       5054
            "#]],
        );
    }

    #[test]
    fn costs_of_updating_a_field_next_to_a_large_array() {
        check_costs(
            indoc! {r#"
                record Item {
                  id: Int,
                  label: String,
                }

                record Store {
                  items: Array[Item],
                  count: Int,
                }

                page Test {
                  state fn body() -> Html {
                    let (store, set_store) = state!(Store {items: [], count: 0});
                    let create = mut |_: ClickEvent| set_store(|s| Store {
                      ...s,
                      items: (1..=1000).map(|id| Item {id: id, label: "item " + id.to_string()}),
                    });
                    let bump = mut |_: ClickEvent| set_store(|s| Store {...s, count: s.count + 1});
                    let copy = mut |_: ClickEvent| set_store(|s| Store {...s, items: s.items.filter(|item| item.id > 0)});
                    <div>
                      <button on:click={create}>create</button>
                      <button on:click={bump}>bump</button>
                      <button on:click={copy}>copy</button>
                      <p>{store.count.to_string()}</p>
                      <ul>
                        {for item in store.items key item.id {
                          <li>{item.label}</li>
                        }}
                      </ul>
                    </div>
                  }
                }
            "#},
            &[
                ("create 1000 items", "button", 0),
                ("bump count", "button", 1),
                ("bump count", "button", 1),
                ("copy items", "button", 2),
            ],
            expect![[r#"
                step               alloc  alloc_byte  realloc  live_alloc  live_byte  live_obj  live_arr
                mount                366       24906      198        +237     +16552       +83       +23
                create 1000 items  67007     4196352    29124      +50024   +3171272    +18009     +7000
                bump count            53        3527       21          +0         +0        +0        +0
                bump count            53        3527       21          +0         +0        +0        +0
                copy items          6110      350189      167          +6       +360        +3        +0

                computation        created  marked  queued   run
                mount                    7       0       0     7
                create 1000 items     1000       7       3  1006
                bump count               0       7       3     5
                bump count               0       7       3     5
                copy items               0       7       3     6

                dom_create         clone_node  create_comment  create_element  create_text_node
                mount                       1               2               6                 3
                create 1000 items        1000               0               1                 0
                bump count                  0               0               0                 0
                bump count                  0               0               0                 0
                copy items                  0               0               0                 0

                dom_read           first_child  next_sibling  parent_node
                mount                        2             5            0
                create 1000 items         1002             0            2
                bump count                   1             0            2
                bump count                   1             0            2
                copy items                   2          2001            2

                dom_write          append_child  data  insert_before  text_content
                mount                        10     0              1             1
                create 1000 items             0     0           1000          1000
                bump count                    0     1              0             0
                bump count                    0     1              0             0
                copy items                    0     0              0             0

                loop               item_created  item_reused
                mount                         0            0
                create 1000 items          1000            0
                bump count                    0            0
                bump count                    0            0
                copy items                    0         1000

                observers          added
                mount                  8
                create 1000 items   1000
                bump count             0
                bump count             0
                copy items             0
            "#]],
        );
    }

    #[test]
    fn costs_of_a_loop_over_a_range() {
        check_costs(
            indoc! {r#"
                page Test {
                  state fn body() -> Html {
                    let (count, set_count) = state!(0);
                    let bump = mut |_: ClickEvent| set_count(|c| c + 1);
                    <div>
                      <button on:click={bump}>bump</button>
                      <ul>
                        {for i in 1..=100 {
                          <li class="item">
                            <span>{"item " + i.to_string()}</span>
                            <span>{count.to_string()}</span>
                          </li>
                        }}
                      </ul>
                    </div>
                  }
                }
            "#},
            &[("bump", "button", 0)],
            expect![[r#"
                step   alloc  alloc_byte  realloc  live_alloc  live_byte  live_obj  live_arr
                mount   7817      543051     4364       +3305    +243680     +1138      +207
                bump     156        7813       36          +7      +2624        +3        +0

                computation  created  marked  queued  run
                mount            102       0       0  102
                bump               0     102     100  102

                dom_create  clone_node  create_comment  create_element  create_text_node
                mount              101               2               6                 1
                bump                 0               0               0                 0

                dom_read  first_child  next_sibling  parent_node
                mount             201           102            0
                bump              100             0            2

                dom_write  append_child  data  insert_before  set_attr  text_content
                mount                 7     0            101         1           200
                bump                  0   100              0         0             0

                observers  added
                mount        102
                bump           0
            "#]],
        );
    }
    #[test]
    fn costs_of_arm_and_capture_inputs() {
        check_costs(
            indoc! {r#"
                page Test {
                  state fn body() -> Html {
                    let (pair, set_pair) = state!(Some((0, 0)));
                    let (label, _) = state!("a");
                    let (count, set_count) = state!(0);
                    let bump_first = mut |_: ClickEvent| set_pair(|p| match p {
                      Some((a, b)) => Some((a + 1, b)),
                      None => None,
                    });
                    let bump_count = mut |_: ClickEvent| set_count(|c| c + 1);
                    let show = || -> Html {
                      <p>{label}{count.to_string()}</p>
                    };
                    <div>
                      <button on:click={bump_first}>first</button>
                      <button on:click={bump_count}>count</button>
                      {match pair {
                        Some((a, b)) => <p>{a.to_string()}{b.to_string()}</p>,
                        None => <p></p>,
                      }}
                      {show()}
                    </div>
                  }
                }
            "#},
            &[("first", "button", 0), ("count", "button", 1)],
            expect![[r#"
                step   alloc  alloc_byte  realloc  live_alloc  live_byte  live_obj  live_arr
                mount    672       42452      344        +476     +31208      +165       +56
                first     72        4847       22          +7       +400        +3        +0
                count     59        4199       21          +0         +0        +0        +0

                computation  created  marked  queued  run
                mount             15       0       0   15
                first              0       5       3    4
                count              0       6       3    5

                dom_create  clone_node  create_comment  create_element  create_text_node
                mount                3               6               5                 6
                first                0               0               0                 0
                count                0               0               0                 0

                dom_read  first_child  next_sibling  parent_node
                mount               3             8            0
                first               0             0            2
                count               0             0            2

                dom_write  append_child  data  insert_before
                mount                14     4              3
                first                 0     1              0
                count                 0     1              0

                observers  added
                mount         16
                first          0
                count          0
            "#]],
        );
    }

    #[test]
    fn costs_of_sliding_a_window() {
        check_costs(
            indoc! {r#"
                record Row {
                  id: Int,
                  label: String,
                }

                page Test {
                  state fn body() -> Html {
                    let rows = (1..=1000).map(|id| Row {id: id, label: "item " + id.to_string()});
                    let (start, set_start) = state!(0);
                    let forward_1 = mut |_: ClickEvent| set_start(|s| s + 1);
                    let forward_10 = mut |_: ClickEvent| set_start(|s| s + 10);
                    let forward_100 = mut |_: ClickEvent| set_start(|s| s + 100);
                    let backward_10 = mut |_: ClickEvent| set_start(|s| s - 10);
                    let backward_1 = mut |_: ClickEvent| set_start(|s| s - 1);
                    <div>
                      <button on:click={forward_1}>forward 1</button>
                      <button on:click={forward_10}>forward 10</button>
                      <button on:click={forward_100}>forward 100</button>
                      <button on:click={backward_10}>backward 10</button>
                      <button on:click={backward_1}>backward 1</button>
                      <ul>
                        {for row in rows.slice(start, start + 100) key row.id {
                          <li>{row.label}</li>
                        }}
                      </ul>
                    </div>
                  }
                }
            "#},
            &[
                ("forward 1", "button", 0),
                ("forward 10", "button", 1),
                ("forward 100", "button", 2),
                ("backward 10", "button", 3),
                ("backward 1", "button", 4),
            ],
            expect![[r#"
                step         alloc  alloc_byte  realloc  live_alloc  live_byte  live_obj  live_arr
                mount        12355      747232     3196       +8005    +524640     +2793      +722
                forward 1      771       44333      153         +17      +1000        +8        +0
                forward 10    1249       75093      411          +0         +0        +0        +0
                forward 100   6175      390101     2969          +0      +1024        +0        +0
                backward 10   1254       77837      417          +0         +0        +0        +0
                backward 1     760       48445      158          +0         +0        +0        +0

                computation  created  disposed  marked  queued  run
                mount            106         0       0       0  106
                forward 1          1         1       6       2    7
                forward 10        10        10       6       2   16
                forward 100      100       100       6       2  106
                backward 10       10        10       6       2   16
                backward 1         1         1       6       2    7

                dom_create   clone_node  create_comment  create_element  create_text_node
                mount               101               2               8                 5
                forward 1             1               0               0                 0
                forward 10           10               0               0                 0
                forward 100         100               0               0                 0
                backward 10          10               0               0                 0
                backward 1            1               0               0                 0

                dom_read     first_child  next_sibling  parent_node
                mount                101             6            0
                forward 1              3           201            2
                forward 10            12           201            2
                forward 100          102           100            2
                backward 10           12           191            2
                backward 1             3           200            2

                dom_write    append_child  insert_before  remove_child  text_content
                mount                  13            101             0           100
                forward 1               0              1             1             1
                forward 10              0             10            10            10
                forward 100             0            100             0           101
                backward 10             0             10            10            10
                backward 1              0              1             1             1

                loop         item_created  item_disposed  item_reused
                mount                 100              0            0
                forward 1               1              1           99
                forward 10             10             10           90
                forward 100           100            100            0
                backward 10            10             10           90
                backward 1              1              1           99

                observers    added  compacted
                mount          108          0
                forward 1        1          1
                forward 10      10         10
                forward 100    100        100
                backward 10     10         10
                backward 1       1          1
            "#]],
        );
    }

    #[test]
    fn costs_of_branches_in_rows() {
        check_costs(
            indoc! {r#"
                record Row {
                  id: Int,
                  level: Option[Int],
                }

                fn raise(level: Option[Int]) -> Option[Int] {
                  match level {
                    Some(n) => Some(n + 1),
                    None => Some(1),
                  }
                }

                page Test {
                  state fn body() -> Html {
                    let (rows, set_rows) = state!((1..=100).map(|id| Row {id: id, level: None}));
                    let raise_first = mut |_: ClickEvent| set_rows(|rs| rs.map(|row| match row.id == 1 {
                      true => Row {...row, level: raise(row.level)},
                      false => row,
                    }));
                    let raise_all = mut |_: ClickEvent| set_rows(|rs| rs.map(|row| Row {...row, level: raise(row.level)}));
                    let reset_all = mut |_: ClickEvent| set_rows(|rs| rs.map(|row| Row {...row, level: None}));
                    let badge = |id: Int| -> Html {
                      <em>{id.to_string()}</em>
                    };
                    <div>
                      <button on:click={raise_first}>raise first</button>
                      <button on:click={raise_all}>raise all</button>
                      <button on:click={reset_all}>reset all</button>
                      <ul>
                        {for row in rows key row.id {
                          <li>
                            {match row.level {
                              Some(n) => <b>{n.to_string()}</b>,
                              None => <i></i>,
                            }}
                            {badge(row.id)}
                          </li>
                        }}
                      </ul>
                    </div>
                  }
                }
            "#},
            &[
                ("raise first", "button", 0),
                ("raise all", "button", 1),
                ("raise all again", "button", 1),
                ("reset all", "button", 2),
            ],
            expect![[r#"
                step             alloc  alloc_byte  realloc  live_alloc  live_byte  live_obj  live_arr
                mount            30554     1855532    12851      +22428   +1406312     +7880     +2919
                raise first        815       47271      161         +44      +2744       +16        +3
                raise all         9434      554629     3015       +2573    +152992      +792      +297
                raise all again   2306      170509      522          +0         +0        +0        +0
                reset all         6204      371893     1628       -2600    -149600      -800      -300

                computation      created  disposed  marked  queued  run
                mount                704         0       0       0  704
                raise first            1         0       9       5    9
                raise all             99         0     505     303  503
                raise all again        0         0     604     402  404
                reset all              0       100     504     302  404

                dom_create       clone_node  create_comment  create_element  create_text_node
                mount                   301               6               8                 3
                raise first               1               0               1                 0
                raise all                99               0               0                 0
                raise all again           0               0               0                 0
                reset all               100               0               0                 0

                dom_read         first_child  next_sibling  parent_node
                mount                    201           304            0
                raise first                3           204            3
                raise all                102           498          101
                raise all again          102           201            2
                reset all                  2           501          102

                dom_write        append_child  data  insert_before  remove_child  text_content
                mount                      13     0            301             0           100
                raise first                 0     0              1             1             1
                raise all                   0     1             99            99            99
                raise all again             0   100              0             0             0
                reset all                   0     0            100           100             0

                loop             item_created  item_reused
                mount                     100            0
                raise first                 0          100
                raise all                   0          100
                raise all again             0          100
                reset all                   0          100

                observers        added  compacted
                mount              705          0
                raise first          1          0
                raise all           99          0
                raise all again      0          0
                reset all            0        100
            "#]],
        );
    }
}
