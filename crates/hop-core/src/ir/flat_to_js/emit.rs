use std::collections::HashMap;

use crate::display::join;
use crate::hop::typing::{CaseVar, Decision, NumericType, compile_decision_tree};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_program::{
    ArrayLoopKind, FlatBinding, FlatBlock, FlatMatch, FlatOp, FlatProgram,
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
        let reactive = function.modifier == IrModifier::Render;
        let scope = reactive.then_some("s");
        let parameters = (scope
            .map(|scope| format!("{scope} /*: Scope */"))
            .into_iter())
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
        if lambda.modifier != IrModifier::Render {
            continue;
        }
        let names = join(lambda.captures.iter().map(|capture| capture.var), ", ");
        let captures = join(
            (lambda.captures.iter()).map(|capture| types::value(&capture.typ, true)),
            ", ",
        );
        let parameters: String = (lambda.parameters.iter())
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
        let args: Vec<String> = (entry.parameters.iter())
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
                    let args: String = (args.iter())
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
            let lambda = (program.lambdas.iter())
                .find(|lambda| lambda.id == *id)
                .expect("the program declares the lambda");
            let parameters = (lambda.parameters.iter())
                .map(|p| format!("{} /*: {} */", p.var, types::value(&p.typ, false)));
            let arrow = format!(
                "({}) /*: {} */ => {{",
                join(parameters, ", "),
                types::value(&lambda.return_type, false)
            );
            let (head, tail) = match lambda.captures.is_empty() {
                true => (arrow, "}".to_string()),
                false => {
                    let names = (lambda.captures.iter())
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
            let args: String = (args.iter())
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
        FlatOp::ArrayLoop(loop_) => {
            let array = read(analysis, loop_.array);
            let (call, result) = match (loop_.kind, &binding.binder.typ) {
                (ArrayLoopKind::Filter, _) => (format!("{array}.filter("), "boolean".to_string()),
                (ArrayLoopKind::Map, FlatType::Data(FlatDataType::Array(result))) => {
                    (format!("{array}.map("), types::data(result))
                }
                (ArrayLoopKind::Map, typ) => unreachable!("a map gives an Array, not {typ:?}"),
                (ArrayLoopKind::All, _) => (format!("{array}.every("), "boolean".to_string()),
                (ArrayLoopKind::Any, _) => (format!("{array}.some("), "boolean".to_string()),
                (ArrayLoopKind::Find, _) => {
                    (format!("$.arrayFind({array}, "), "boolean".to_string())
                }
            };
            let head = format!(
                "{call}({} /*: {} */) /*: {result} */ => {{",
                loop_.var.var,
                types::data(&loop_.var.typ)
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
            out.nest(|out| write_block(out, program, analysis, None, &loop_.body, "return"));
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
            let key = (for_.key).map_or("null".to_string(), |key| read(analysis, key));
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
            let key = (for_.key).map_or("null".to_string(), |key| tracked(analysis, key));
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
    let mut leaves = vec![0; match_.arms.len()];
    count_leaves(&decision, &mut leaves);
    if !tracked_arms && leaves.iter().all(|count| *count <= 1) {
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
        let mut binds = Vec::new();
        (arm.pattern).for_each_binding(&mut |binder| binds.push(binder.clone()));
        match tracked_arms {
            true => {
                let names = join(binds.iter().map(|binder| binder.var), ", ");
                let tuple = join(
                    (binds.iter()).map(|binder| format!("Tracked<{}>", types::data(&binder.typ))),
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
                let parameters = (binds.iter())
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
    let leaf = |arm: usize, args: String| match tracked_arms {
        true => format!("$.arm({arm}, {var}a{arm}, [{args}])"),
        false => format!("{var}a{arm}({args})"),
    };
    let paths = &mut HashMap::from([(CaseVar(0), subject)]);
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
            bind_subject(out);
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
            (arm.pattern).for_each_binding(&mut |binder| {
                let source = (body.bindings.iter())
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
                let binding = (body.bindings.iter())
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
            branch(&mut lines, path, then);
            lines.extend(tree(&false_case.body, binders, paths, leaf));
        }
        Decision::SwitchOption {
            variable,
            some_case,
            none_case,
        } => {
            let path = paths[&variable.id].clone();
            paths.insert(some_case.var.id, format!("{path}.value"));
            let none = tree(&none_case.body, binders, paths, leaf);
            branch(&mut lines, format!("{path}._tag === \"None\""), none);
            lines.extend(tree(&some_case.body, binders, paths, leaf));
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
        let fields = (fields.iter())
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
        IrDataOp::StringIsEmpty(a) => format!("({} === \"\")", r(a)),
        IrDataOp::OptionIsSome(a) => format!("({}._tag === \"Some\")", r(a)),
        IrDataOp::OptionIsNone(a) => format!("({}._tag === \"None\")", r(a)),
        IrDataOp::IntToString(a) => format!("String({})", r(a)),
        IrDataOp::FloatToInt(a) => format!("$.floatToInt({})", r(a)),
        IrDataOp::IntToFloat(a) => r(a),
        IrDataOp::IntIsMultipleOf(a, b) => format!("$.isMultipleOf({}, {})", r(a), r(b)),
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
    use crate::document::Document;
    use crate::hop::typing::{ComparableType, NumericType, Ty};
    use crate::ir::browser::worker::Worker;
    use crate::ir::flat_html_element::FlatAttribute;
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_program_generator::random_program_with_test_view;
    use crate::ir::flat_type_declarations_builder::FlatTypeDeclarationsBuilder;
    use crate::ir::optimize_flat;
    use crate::ir::quick_browser::{QuickBrowser, Usage};
    use crate::ir::runtime::EvalError;
    use crate::ir::runtime::page_runtime::PageRuntime;
    use crate::root_contained_file_path::RootContainedFilePath;
    use crate::session::Session;
    use crate::symbols::attribute_name::AttributeName;
    use crate::symbols::type_name::TypeName;
    use arbitrary::Unstructured;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use std::collections::{BTreeMap, BTreeSet, HashMap};
    use tabular::{Row, Table};

    const MAX_SEED_BYTES: u32 = 16_384;

    #[test]
    #[ignore]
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
            (worker.mount(&flat, entry))
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| panic!("after mounting: {error}\n\n{}", context()));
            (worker.load(&flat, entry, false))
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| panic!("after loading again: {error}\n\n{}", context()));
            (worker.mount(&flat, entry))
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| {
                    panic!("after mounting in a second root: {error}\n\n{}", context())
                });
            let mut steps = Vec::new();
            for (position, choice) in choices.into_iter().enumerate() {
                if position == choices.len() / 2 {
                    (worker.load(&flat, entry, true))
                        .and_then(|()| worker.check(&runtime))
                        .unwrap_or_else(|error| {
                            panic!(
                                "after clicks {steps:?} and a hot reload: {error}\n\n{}",
                                context()
                            )
                        });
                }
                let clickable: Vec<usize> = (runtime.shown().iter().enumerate())
                    .filter(|(_, shown)| shown.clickable)
                    .map(|(index, _)| index)
                    .collect();
                if clickable.is_empty() {
                    break;
                }
                let index = clickable[usize::from(choice) % clickable.len()];
                let label = runtime.shown()[index].label;
                steps.push(label);
                if worker.element_is_disabled(index) {
                    continue;
                }
                if runtime.click(label).is_err() {
                    break;
                }
                (worker.click(index))
                    .and_then(|()| worker.check(&runtime))
                    .unwrap_or_else(|error| {
                        panic!("after clicks {steps:?}: {error}\n\n{}", context())
                    });
            }
            (worker.load(&flat, entry, true))
                .and_then(|()| worker.check(&runtime))
                .unwrap_or_else(|error| {
                    panic!(
                        "after clicks {steps:?} and a hot reload: {error}\n\n{}",
                        context()
                    )
                });
            let reopened = PageRuntime::open(&flat, entry, HashMap::new())
                .expect("the evaluator opens the program again");
            (worker.load(&flat, entry, false))
                .and_then(|()| worker.check(&reopened))
                .unwrap_or_else(|error| {
                    panic!(
                        "after clicks {steps:?} and loading again: {error}\n\n{}",
                        context()
                    )
                });
            if let Ok(other_runtime) = PageRuntime::open(&other, entry, HashMap::new()) {
                (worker.load(&other, entry, false))
                    .and_then(|()| worker.check(&other_runtime))
                    .unwrap_or_else(|error| {
                        panic!(
                            "after clicks {steps:?} and loading another program: {error}\n\n{}\nOther Flat:\n{other}\nOther JS:\n{}",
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
    #[ignore]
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

    fn check(program: FlatProgram, expected: Expect) {
        let js = emit(&program, &[("entry", EntrypointId::new(0))]);
        expected.assert_eq(&format!("-- flat --\n{program}\n-- js --\n{js}"));
    }

    #[test]
    fn text() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| t.text("hello"))
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("hello")
                  v0
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v0 /*: DomText */ = $.text("hello");
                  return v0;
                }
            "#]],
        );
    }

    #[test]
    fn element_with_text() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| t.element("p", [], Some(t.text("hello"))))
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0() -> Html {
                  let v0: Html = text("hello")
                  let v1: Html = element("p", {}, v0)
                  v1
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["p", [], ["hello"]]);
                export function entry(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: DomElement */ = t0();
                  return v1;
                }
            "#]],
        );
    }

    #[test]
    fn escaped_parameter() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    t.escape(t.param("name"))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: Html = escape(v0)
                  v1
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v1 /*: DomText */ = $.text(v0);
                  return v1;
                }
            "#]],
        );
    }

    #[test]
    fn escaped_int_literal() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| t.escape(t.int_to_string(t.int(1))))
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0() -> Html {
                  let v0: Int = 1
                  let v1: String = int_to_string(v0)
                  let v2: Html = escape(v1)
                  v2
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v0 /*: number */ = 1;
                  const v1 /*: string */ = String(v0);
                  const v2 /*: DomText */ = $.text(v1);
                  return v2;
                }
            "#]],
        );
    }

    #[test]
    fn concatenated_string() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    t.escape(t.string_concat([t.str("Hello, "), t.param("name")]))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: String = "Hello, "
                  let v2: String = string_concat(v1, v0)
                  let v3: Html = escape(v2)
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v1 /*: string */ = "Hello, ";
                  const v2 /*: string */ = ("" + v1 + v0);
                  const v3 /*: DomText */ = $.text(v2);
                  return v3;
                }
            "#]],
        );
    }

    #[test]
    fn element_with_attributes() {
        check(
            FlatProgramBuilder::new()
                .entrypoint(
                    "Test",
                    [("href", Ty::String), ("disabled", Ty::Bool)],
                    |t| {
                        let class = (
                            AttributeName::parse("class").unwrap(),
                            FlatAttribute::Constant(Some(CheapString::new("link".to_string()))),
                        );
                        let href = t.attr_value("href", t.param("href"));
                        let disabled = t.attr_presence("disabled", t.param("disabled"));
                        t.element("a", [class, href, disabled], Some(t.text("Home")))
                    },
                )
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  href@v0: String,
                  disabled@v1: Bool,
                ) -> Html {
                  let v2: Html = text("Home")
                  let v3: Html = element("a", {class: "link", href: v0, disabled: v1}, v2)
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["a", ["class", "link"], ["Home"]]);
                export function entry(s /*: Scope */, args /*: { "href": string, "disabled": boolean } */) /*: Html */ {
                  const v0 /*: string */ = args["href"];
                  const v1 /*: boolean */ = args["disabled"];
                  const v3 /*: DomElement */ = t0();
                  v3.setAttribute("href", v0);
                  v3.toggleAttribute("disabled", v1);
                  return v3;
                }
            "#]],
        );
    }

    #[test]
    fn call_to_render_function() {
        check(
            FlatProgramBuilder::new()
                .render_function("Greeting", [("name", Ty::String)], Ty::Html, |t| {
                    t.element("p", [], Some(t.escape(t.param("name"))))
                })
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    t.call("Greeting", [t.param("name")])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render fn Greeting@f0(
                  name@v0: String,
                ) -> Html {
                  let v1: Html = escape(v0)
                  let v2: Html = element("p", {}, v1)
                  v2
                }
                entrypoint Test@e0(
                  name@v3: String,
                ) -> Html {
                  let v4: Html = f0(v3)
                  v4
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["p", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<string> */) /*: Html */ {
                  const v2 /*: DomElement */ = t0();
                  $.effect(s, [v0], () => { $.setText(v2, $.read(v0)); });
                  return v2;
                }
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v3 /*: string */ = args["name"];
                  const v4 /*: Html */ = f0($.createCallScope(s, 4), $.constant(v3));
                  return v4;
                }
            "#]],
        );
    }

    #[test]
    fn match_on_bool() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("on", Ty::Bool)], |t| {
                    t.match_(t.param("on"), |m| {
                        m.arm(Pat::True, |t, _| t.text("on"));
                        m.arm(Pat::False, |t, _| t.text("off"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  on@v0: Bool,
                ) -> Html {
                  let v3: Html = match v0 {
                    true => {
                      let v1: Html = text("on")
                      v1
                    }
                    false => {
                      let v2: Html = text("off")
                      v2
                    }
                  }
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: { "on": boolean } */) /*: Html */ {
                  const v0 /*: boolean */ = args["on"];
                  const v3s /*: boolean */ = v0;
                  let v3 /*: Html */;
                  if (v3s) {
                    const v3scope /*: Scope */ = $.createArmScope(s, 3, 0);
                    const v1 /*: DomText */ = $.text("on");
                    v3 = v1;
                  } else {
                    const v3scope /*: Scope */ = $.createArmScope(s, 3, 1);
                    const v2 /*: DomText */ = $.text("off");
                    v3 = v2;
                  }
                  return v3;
                }
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_gives_data() {
        check(
            FlatProgramBuilder::new()
                .render_function(
                    "Label",
                    [("on", Ty::Bool), ("name", Ty::String)],
                    Ty::Html,
                    |t| {
                        let label = t.match_(t.param("on"), |m| {
                            m.arm(Pat::True, |t, _| {
                                t.string_concat([t.str("on "), t.param("name")])
                            });
                            m.arm(Pat::False, |t, _| t.str("off"));
                        });
                        t.escape(label)
                    },
                )
                .entrypoint("Test", [("on", Ty::Bool), ("name", Ty::String)], |t| {
                    t.call("Label", [t.param("on"), t.param("name")])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render fn Label@f0(
                  on@v0: Bool,
                  name@v1: String,
                ) -> Html {
                  let v5: String = match v0 {
                    true => {
                      let v2: String = "on "
                      let v3: String = string_concat(v2, v1)
                      v3
                    }
                    false => {
                      let v4: String = "off"
                      v4
                    }
                  }
                  let v6: Html = escape(v5)
                  v6
                }
                entrypoint Test@e0(
                  on@v7: Bool,
                  name@v8: String,
                ) -> Html {
                  let v9: Html = f0(v7, v8)
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v0 /*: Tracked<boolean> */, v1 /*: Tracked<string> */) /*: Html */ {
                  const v5 /*: Tracked<string> */ = $.memo(s, [v0, v1], () => {
                    const v5s /*: boolean */ = $.read(v0);
                    let v5 /*: string */;
                    if (v5s) {
                      const v2 /*: string */ = "on ";
                      const v3 /*: string */ = ("" + v2 + $.read(v1));
                      v5 = v3;
                    } else {
                      const v4 /*: string */ = "off";
                      v5 = v4;
                    }
                    return v5;
                  });
                  const v6 /*: DomText */ = $.text("");
                  $.effect(s, [v5], () => { v6.data = $.read(v5); });
                  return v6;
                }
                export function entry(s /*: Scope */, args /*: { "on": boolean, "name": string } */) /*: Html */ {
                  const v7 /*: boolean */ = args["on"];
                  const v8 /*: string */ = args["name"];
                  const v9 /*: Html */ = f0($.createCallScope(s, 9), $.constant(v7), $.constant(v8));
                  return v9;
                }
            "#]],
        );
    }

    #[test]
    fn memos_that_only_a_sink_reads_fold_into_it() {
        check(
            FlatProgramBuilder::new()
                .render_function(
                    "Row",
                    [("on", Ty::Bool), ("name", Ty::String)],
                    Ty::Html,
                    |t| {
                        let class = t.match_(t.param("on"), |m| {
                            m.arm(Pat::True, |t, _| t.str("danger"));
                            m.arm(Pat::False, |t, _| t.str(""));
                        });
                        let hidden = t.not(t.param("on"));
                        let label = t.string_concat([t.str("item "), t.param("name")]);
                        let title = t.string_concat([t.str("about "), t.param("name")]);
                        let heading = t.element("b", [], Some(t.escape(title)));
                        t.element(
                            "li",
                            [
                                t.attr_value("class", class),
                                t.attr_presence("hidden", hidden),
                            ],
                            Some(t.html_concat([heading, t.escape(label)])),
                        )
                    },
                )
                .entrypoint("Test", [("on", Ty::Bool), ("name", Ty::String)], |t| {
                    t.call("Row", [t.param("on"), t.param("name")])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render fn Row@f0(
                  on@v0: Bool,
                  name@v1: String,
                ) -> Html {
                  let v4: String = match v0 {
                    true => {
                      let v2: String = "danger"
                      v2
                    }
                    false => {
                      let v3: String = ""
                      v3
                    }
                  }
                  let v5: Bool = bool_not(v0)
                  let v6: String = "item "
                  let v7: String = string_concat(v6, v1)
                  let v8: String = "about "
                  let v9: String = string_concat(v8, v1)
                  let v10: Html = escape(v9)
                  let v11: Html = element("b", {}, v10)
                  let v12: Html = escape(v7)
                  let v13: Html = concat(v11, v12)
                  let v14: Html = element("li", {class: v4, hidden: v5}, v13)
                  v14
                }
                entrypoint Test@e0(
                  on@v15: Bool,
                  name@v16: String,
                ) -> Html {
                  let v17: Html = f0(v15, v16)
                  v17
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["li", [], [["b", [], []], ""]]);
                function f0(s /*: Scope */, v0 /*: Tracked<boolean> */, v1 /*: Tracked<string> */) /*: Html */ {
                  const v4 /*: () => string */ = () => {
                    const v4s /*: boolean */ = $.read(v0);
                    let v4 /*: string */;
                    if (v4s) {
                      const v2 /*: string */ = "danger";
                      v4 = v2;
                    } else {
                      const v3 /*: string */ = "";
                      v4 = v3;
                    }
                    return v4;
                  };
                  const v5 /*: () => boolean */ = () => (!$.read(v0));
                  const v6 /*: string */ = "item ";
                  const v7 /*: () => string */ = () => ("" + v6 + $.read(v1));
                  const v8 /*: string */ = "about ";
                  const v9 /*: () => string */ = () => ("" + v8 + $.read(v1));
                  const v14 /*: DomElement */ = t0();
                  const v11 = v14.firstChild;
                  ASSERT(v11 instanceof Element, "a clone has the shape of its template");
                  const v12 = v11.nextSibling;
                  ASSERT(v12 instanceof Text, "a clone has the shape of its template");
                  $.effect(s, [v0], (last /*: string | void */) => {
                    const next = v4();
                    if (next !== last) v14.setAttribute("class", next);
                    return next;
                  });
                  $.effect(s, [v0], (last /*: boolean | void */) => {
                    const next = v5();
                    if (next !== last) v14.toggleAttribute("hidden", next);
                    return next;
                  });
                  $.effect(s, [v1], (last /*: string | void */) => {
                    const next = v9();
                    if (next !== last) $.setText(v11, next);
                    return next;
                  });
                  $.effect(s, [v1], (last /*: string | void */) => {
                    const next = v7();
                    if (next !== last) v12.data = next;
                    return next;
                  });
                  return v14;
                }
                export function entry(s /*: Scope */, args /*: { "on": boolean, "name": string } */) /*: Html */ {
                  const v15 /*: boolean */ = args["on"];
                  const v16 /*: string */ = args["name"];
                  const v17 /*: Html */ = f0($.createCallScope(s, 17), $.constant(v15), $.constant(v16));
                  return v17;
                }
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_applies_a_render_closure_it_binds() {
        check(
            FlatProgramBuilder::new()
                .render_function(
                    "Count",
                    [("count", Ty::option(Ty::render_function([], Ty::Int)))],
                    Ty::Html,
                    |t| {
                        let count = t.match_(t.param("count"), |m| {
                            m.arm(Pat::some(Pat::bind("f")), |t, b| {
                                t.apply(b.binding("f"), [])
                            });
                            m.arm(Pat::None, |t, _| t.int(0));
                        });
                        t.escape(t.int_to_string(count))
                    },
                )
                .entrypoint("Test", [], |t| {
                    let one = t.render_lambda([], |t, _| t.int(1));
                    t.call("Count", [t.some(one)])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render fn Count@f0(
                  count@v0: Option[render () -> Int],
                ) -> Html {
                  let v4: Int = match v0 {
                    Some(v1: render () -> Int) => {
                      let v2: Int = v1()
                      v2
                    }
                    None => {
                      let v3: Int = 0
                      v3
                    }
                  }
                  let v5: String = int_to_string(v4)
                  let v6: Html = escape(v5)
                  v6
                }
                render lambda l0[]() -> Int {
                  let v7: Int = 1
                  v7
                }
                entrypoint Test@e0() -> Html {
                  let v8: render () -> Int = l0[]
                  let v9: Option[render () -> Int] = Some(v8)
                  let v10: Html = f0(v9)
                  v10
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v0 /*: Tracked<Option<RenderFn<[], Tracked<number>>>> */) /*: Html */ {
                  const v4a0 = (v4scope /*: Scope */, [v1] /*: Readonly<[Tracked<RenderFn<[], Tracked<number>>>]> */) /*: Tracked<number> */ => {
                    const v2 /*: Tracked<number> */ = $.apply(v4scope, 2, v1);
                    return v2;
                  };
                  const v4a1 = (v4scope /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<number> */ => {
                    const v3 /*: number */ = 0;
                    return $.constant(v3);
                  };
                  const v4 /*: Tracked<number> */ = $.match(s, 4, [v0], () => {
                    const v4s /*: Option<RenderFn<[], Tracked<number>>> */ = $.read(v0);
                    return (
                      v4s._tag === "None" ? $.arm(1, v4a1, []) :
                      $.arm(0, v4a0, [v4s.value])
                    );
                  });
                  const v5 /*: Tracked<string> */ = $.memo(s, [v4], () => String($.read(v4)));
                  const v6 /*: DomText */ = $.text("");
                  $.effect(s, [v5], () => { v6.data = $.read(v5); });
                  return v6;
                }
                function l0(s /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<number> */ {
                  const v7 /*: number */ = 1;
                  return $.constant(v7);
                }
                export function entry(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v8 /*: RenderFn<[], Tracked<number>> */ = $.renderFn(0, l0, []);
                  const v9 /*: Option<RenderFn<[], Tracked<number>>> */ = ({_tag: "Some", value: v8});
                  const v10 /*: Html */ = f0($.createCallScope(s, 10), $.constant(v9));
                  return v10;
                }
            "#]],
        );
    }

    #[test]
    fn keyed_loop_whose_key_captures_a_tracked_value() {
        check(
            FlatProgramBuilder::new()
                .entrypoint(
                    "Test",
                    [("prefix", Ty::String), ("items", Ty::array(Ty::String))],
                    |t| {
                        let prefix = t.param("prefix");
                        let items = t
                            .html_for_keyed(t.param("items"), |t, item| {
                                t.string_concat([prefix, item])
                            })
                            .body(|t, item| t.element("li", [], Some(t.escape(item))));
                        t.element("ul", [], Some(items))
                    },
                )
                .build()
                .unwrap(),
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
                entrypoint Test@e0(
                  prefix@v0: String,
                  items@v1: Array[String],
                ) -> Html {
                  let v5: (String) -> String = l0[v0]
                  let v9: Html = for v6: String in v1 key v5 {
                    let v7: Html = escape(v6)
                    let v8: Html = element("li", {}, v7)
                    v8
                  }
                  let v10: Html = element("ul", {}, v9)
                  v10
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], []]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                export function entry(s /*: Scope */, args /*: { "prefix": string, "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: string */ = args["prefix"];
                  const v1 /*: ReadonlyArray<string> */ = args["items"];
                  const v5 /*: Fn<[string], string> */ = ((v4 /*: string */) => (v2 /*: string */) /*: string */ => {
                    const v3 /*: string */ = ("" + v4 + v2);
                    return v3;
                  })(v0);
                  const v9 /*: Html */ = $.each(s, 9, v1, v5, (v9scope, v6) => {
                    const v8 /*: DomElement */ = t1();
                    v8.textContent = v6;
                    return v8;
                  });
                  const v10 /*: DomElement */ = t0();
                  $.fill(v10, v9);
                  return v10;
                }
            "#]],
        );
    }

    #[test]
    fn keyed_loop_whose_items_are_their_own_keys() {
        check(
            FlatProgramBuilder::new()
                .render_function("Items", [("ids", Ty::array(Ty::Int))], Ty::Html, |t| {
                    let items = t
                        .html_for_keyed(t.param("ids"), |_, id| id)
                        .body(|t, id| t.element("li", [], Some(t.escape(t.int_to_string(id)))));
                    t.element("ul", [], Some(items))
                })
                .entrypoint("Test", [("ids", Ty::array(Ty::Int))], |t| {
                    t.call("Items", [t.param("ids")])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render fn Items@f0(
                  ids@v0: Array[Int],
                ) -> Html {
                  let v2: (Int) -> Int = l0[]
                  let v7: Html = for v3: Int in v0 key v2 {
                    let v4: String = int_to_string(v3)
                    let v5: Html = escape(v4)
                    let v6: Html = element("li", {}, v5)
                    v6
                  }
                  let v8: Html = element("ul", {}, v7)
                  v8
                }
                lambda l0[](
                  v1: Int,
                ) -> Int {
                  v1
                }
                entrypoint Test@e0(
                  ids@v9: Array[Int],
                ) -> Html {
                  let v10: Html = f0(v9)
                  v10
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], []]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<ReadonlyArray<number>> */) /*: Html */ {
                  const v2 /*: Fn<[number], number> */ = (v1 /*: number */) /*: number */ => {
                    return v1;
                  };
                  const v7 /*: Html */ = $.loopHtml(s, 7, v0, $.constant(v2), (v7scope, v3s) => {
                    const v3 /*: number */ = $.read(v3s);
                    const v4 /*: string */ = String(v3);
                    const v6 /*: DomElement */ = t1();
                    v6.textContent = v4;
                    return v6;
                  });
                  const v8 /*: DomElement */ = t0();
                  $.fill(v8, v7);
                  return v8;
                }
                export function entry(s /*: Scope */, args /*: { "ids": ReadonlyArray<number> } */) /*: Html */ {
                  const v9 /*: ReadonlyArray<number> */ = args["ids"];
                  const v10 /*: Html */ = f0($.createCallScope(s, 10), $.constant(v9));
                  return v10;
                }
            "#]],
        );
    }

    #[test]
    fn template_of_an_element_with_mixed_children() {
        let parameters = [
            ("title", Ty::String),
            ("hidden", Ty::Bool),
            ("name", Ty::String),
            ("items", Ty::array(Ty::String)),
        ];
        check(
            FlatProgramBuilder::new()
                .render_function("Panel", parameters.clone(), Ty::Html, |t| {
                    let heading = t.element("h1", [], Some(t.text("Items")));
                    let count = t.escape(t.int_to_string(t.int(1)));
                    let name = t.escape(t.param("name"));
                    let line =
                        t.element("p", [], Some(t.html_concat([count, t.text(" of "), name])));
                    let items = t.html_for(t.param("items"), |t, item| {
                        t.element("li", [], Some(t.escape(item)))
                    });
                    let go = t.event_handler(|t| t.tuple([]));
                    let button = t.element_on_click("button", [], go, Some(t.text("go")));
                    let attributes = [
                        t.attr_value("title", t.param("title")),
                        t.attr_presence("hidden", t.param("hidden")),
                    ];
                    let children = t.html_concat([heading, line, items, button]);
                    t.element("section", attributes, Some(children))
                })
                .entrypoint("Test", parameters, |t| {
                    let args = ["title", "hidden", "name", "items"].map(|name| t.param(name));
                    t.call("Panel", args)
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render fn Panel@f0(
                  title@v0: String,
                  hidden@v1: Bool,
                  name@v2: String,
                  items@v3: Array[String],
                ) -> Html {
                  let v4: Html = text("Items")
                  let v5: Html = element("h1", {}, v4)
                  let v6: Int = 1
                  let v7: String = int_to_string(v6)
                  let v8: Html = escape(v7)
                  let v9: Html = escape(v2)
                  let v10: Html = text(" of ")
                  let v11: Html = concat(v8, v10, v9)
                  let v12: Html = element("p", {}, v11)
                  let v16: Html = for v13: String in v3 {
                    let v14: Html = escape(v13)
                    let v15: Html = element("li", {}, v14)
                    v15
                  }
                  let v18: mut () -> Tuple[] = l0[]
                  let v19: Html = text("go")
                  let v20: Html = element("button", {}, v19) on_click v18
                  let v21: Html = concat(v5, v12, v16, v20)
                  let v22: Html = element("section", {title: v0, hidden: v1}, v21)
                  v22
                }
                mut lambda l0[]() -> Tuple[] {
                  let v17: Tuple[] = ()
                  v17
                }
                entrypoint Test@e0(
                  title@v23: String,
                  hidden@v24: Bool,
                  name@v25: String,
                  items@v26: Array[String],
                ) -> Html {
                  let v27: Html = f0(v23, v24, v25, v26)
                  v27
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["section", [], [["h1", [], ["Items"]], ["p", [], ["", " of ", ""]], null, null, ["button", [], ["go"]]]]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<string> */, v1 /*: Tracked<boolean> */, v2 /*: Tracked<string> */, v3 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v6 /*: number */ = 1;
                  const v7 /*: string */ = String(v6);
                  const v16 /*: Html */ = $.loopHtml(s, 16, v3, null, (v16scope, v13) => {
                    const v15 /*: DomElement */ = t1();
                    $.effect(v16scope, [v13], () => { $.setText(v15, $.read(v13)); });
                    return v15;
                  });
                  const v18 /*: Fn<[], Readonly<[]>> */ = () /*: Readonly<[]> */ => {
                    const v17 /*: Readonly<[]> */ = [];
                    return v17;
                  };
                  const v22 /*: DomElement */ = t0();
                  const v5 = v22.firstChild;
                  ASSERT(v5 instanceof Element, "a clone has the shape of its template");
                  const v12 = v5.nextSibling;
                  ASSERT(v12 instanceof Element, "a clone has the shape of its template");
                  const v8 = v12.firstChild;
                  ASSERT(v8 instanceof Text, "a clone has the shape of its template");
                  const v10 = v8.nextSibling;
                  ASSERT(v10 instanceof Text, "a clone has the shape of its template");
                  const v9 = v10.nextSibling;
                  ASSERT(v9 instanceof Text, "a clone has the shape of its template");
                  const v22n7 = v12.nextSibling;
                  ASSERT(v22n7 instanceof Comment, "a clone has the shape of its template");
                  const v22n8 = v22n7.nextSibling;
                  ASSERT(v22n8 instanceof Comment, "a clone has the shape of its template");
                  const v20 = v22n8.nextSibling;
                  ASSERT(v20 instanceof Element, "a clone has the shape of its template");
                  $.effect(s, [v0], () => { v22.setAttribute("title", $.read(v0)); });
                  $.effect(s, [v1], () => { v22.toggleAttribute("hidden", $.read(v1)); });
                  v8.data = v7;
                  $.effect(s, [v2], () => { v9.data = $.read(v2); });
                  $.insert(v22, v22n7, v22n8, v16);
                  $.onClick(v20, v18);
                  return v22;
                }
                export function entry(s /*: Scope */, args /*: { "title": string, "hidden": boolean, "name": string, "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v23 /*: string */ = args["title"];
                  const v24 /*: boolean */ = args["hidden"];
                  const v25 /*: string */ = args["name"];
                  const v26 /*: ReadonlyArray<string> */ = args["items"];
                  const v27 /*: Html */ = f0($.createCallScope(s, 27), $.constant(v23), $.constant(v24), $.constant(v25), $.constant(v26));
                  return v27;
                }
            "#]],
        );
    }

    #[test]
    fn filter_in_render_code_recomputes_on_what_its_body_reads() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("items", Ty::array(Ty::Int))], |t| {
                    let min = t.cell(|t| t.int(1));
                    let value = t.tuple_index(min, 0);
                    let kept = t
                        .array_filter(t.param("items"), |t, n| t.lt(ComparableType::Int, value, n));
                    t.escape(t.int_to_string(t.array_length(kept)))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  items@v0: Array[Int],
                ) -> Html {
                  let v2: Tuple[Int, mut ((Int) -> Int) -> Tuple[]] = cell {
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
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: { "items": ReadonlyArray<number> } */) /*: Html */ {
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
                  return v9;
                }
            "#]],
        );
    }

    #[test]
    fn loop_over_array() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("items", Ty::array(Ty::String))], |t| {
                    let items = t.html_for(t.param("items"), |t, item| {
                        t.element("li", [], Some(t.escape(item)))
                    });
                    t.element("ul", [], Some(items))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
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

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], []]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                export function entry(s /*: Scope */, args /*: { "items": ReadonlyArray<string> } */) /*: Html */ {
                  const v0 /*: ReadonlyArray<string> */ = args["items"];
                  const v4 /*: Html */ = $.each(s, 4, v0, null, (v4scope, v1) => {
                    const v3 /*: DomElement */ = t1();
                    v3.textContent = v1;
                    return v3;
                  });
                  const v5 /*: DomElement */ = t0();
                  $.fill(v5, v4);
                  return v5;
                }
            "#]],
        );
    }

    #[test]
    fn counter() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let count = t.cell(|t| t.int(0));
                    let shown = t.escape(t.int_to_string(t.tuple_index(count, 0)));
                    let bump = t.event_handler(|t| {
                        let increment = t.lambda([FlatType::INT], |t, params| {
                            t.add(NumericType::Int, params[0], t.int(1))
                        });
                        t.apply(t.tuple_index(count, 1), [increment])
                    });
                    t.element_on_click("button", [], bump, Some(shown))
                })
                .build()
                .unwrap(),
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
                  v11: Tuple[Int, mut ((Int) -> Int) -> Tuple[]],
                ]() -> Tuple[] {
                  let v8: (Int) -> Int = l0[]
                  let v9: mut ((Int) -> Int) -> Tuple[] = tuple_index(v11, 1)
                  let v10: Tuple[] = v9(v8)
                  v10
                }
                entrypoint Test@e0() -> Html {
                  let v1: Tuple[Int, mut ((Int) -> Int) -> Tuple[]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  let v12: mut () -> Tuple[] = l1[v1]
                  let v13: Html = element("button", {}, v4) on_click v12
                  v13
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                export function entry(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: number */ = 0;
                    return v0;
                  });
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v3 /*: () => string */ = () => String($.read(v2));
                  const v12 /*: Tracked<Fn<[], Readonly<[]>>> */ = $.memo(s, [v1], () => ((v11 /*: Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]> */) => () /*: Readonly<[]> */ => {
                    const v8 /*: Fn<[number], number> */ = (v5 /*: number */) /*: number */ => {
                      const v6 /*: number */ = 1;
                      const v7 /*: number */ = ((v5 + v6) | 0);
                      return v7;
                    };
                    const v9 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = v11[1];
                    const v10 /*: Readonly<[]> */ = v9(v8);
                    return v10;
                  })($.read(v1)));
                  const v13 /*: DomElement */ = t0();
                  $.onClick(v13, v12);
                  $.effect(s, [v2], (last /*: string | void */) => {
                    const next = v3();
                    if (next !== last) $.setText(v13, next);
                    return next;
                  });
                  return v13;
                }
            "#]],
        );
    }

    #[test]
    fn counter_whose_handler_captures_the_setter() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [], |t| {
                    let count = t.cell(|t| t.int(0));
                    let shown = t.escape(t.int_to_string(t.tuple_index(count, 0)));
                    let set_count = t.tuple_index(count, 1);
                    let bump = t.event_handler(|t| {
                        let increment = t.lambda([FlatType::INT], |t, params| {
                            t.add(NumericType::Int, params[0], t.int(1))
                        });
                        t.apply(set_count, [increment])
                    });
                    t.element_on_click("button", [], bump, Some(shown))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                lambda l0[](
                  v6: Int,
                ) -> Int {
                  let v7: Int = 1
                  let v8: Int = int_add(v6, v7)
                  v8
                }
                mut lambda l1[
                  v11: mut ((Int) -> Int) -> Tuple[],
                ]() -> Tuple[] {
                  let v9: (Int) -> Int = l0[]
                  let v10: Tuple[] = v11(v9)
                  v10
                }
                entrypoint Test@e0() -> Html {
                  let v1: Tuple[Int, mut ((Int) -> Int) -> Tuple[]] = cell {
                    let v0: Int = 0
                    v0
                  }
                  let v2: Int = tuple_index(v1, 0)
                  let v3: String = int_to_string(v2)
                  let v4: Html = escape(v3)
                  let v5: mut ((Int) -> Int) -> Tuple[] = tuple_index(v1, 1)
                  let v12: mut () -> Tuple[] = l1[v5]
                  let v13: Html = element("button", {}, v4) on_click v12
                  v13
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                export function entry(s /*: Scope */, args /*: {} */) /*: Html */ {
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 1, () => {
                    const v0 /*: number */ = 0;
                    return v0;
                  });
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v3 /*: () => string */ = () => String($.read(v2));
                  const v5 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v1)[1];
                  const v12 /*: Fn<[], Readonly<[]>> */ = ((v11 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => () /*: Readonly<[]> */ => {
                    const v9 /*: Fn<[number], number> */ = (v6 /*: number */) /*: number */ => {
                      const v7 /*: number */ = 1;
                      const v8 /*: number */ = ((v6 + v7) | 0);
                      return v8;
                    };
                    const v10 /*: Readonly<[]> */ = v11(v9);
                    return v10;
                  })(v5);
                  const v13 /*: DomElement */ = t0();
                  $.onClick(v13, v12);
                  $.effect(s, [v2], (last /*: string | void */) => {
                    const next = v3();
                    if (next !== last) $.setText(v13, next);
                    return next;
                  });
                  return v13;
                }
            "#]],
        );
    }

    #[test]
    fn render_lambda_with_a_capture() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    let name = t.param("name");
                    let greet =
                        t.render_lambda([], |t, _| t.element("b", [], Some(t.escape(name))));
                    t.apply(greet, [])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                render lambda l0[
                  v3: String,
                ]() -> Html {
                  let v1: Html = escape(v3)
                  let v2: Html = element("b", {}, v1)
                  v2
                }
                entrypoint Test@e0(
                  name@v0: String,
                ) -> Html {
                  let v4: render () -> Html = l0[v0]
                  let v5: Html = v4()
                  v5
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["b", [], []]);
                function l0(s /*: Scope */, [v3] /*: Readonly<[Tracked<string>]> */) /*: Html */ {
                  const v2 /*: DomElement */ = t0();
                  $.effect(s, [v3], () => { $.setText(v2, $.read(v3)); });
                  return v2;
                }
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v4 /*: RenderFn<[], Html> */ = $.renderFn(0, l0, [v0]);
                  const v5 /*: Html */ = $.applyHtml(s, 5, $.constant(v4));
                  return v5;
                }
            "#]],
        );
    }

    #[test]
    fn pure_function_that_chooses_html_by_a_match() {
        check(
            FlatProgramBuilder::new()
                .function(
                    "choose",
                    [("on", Ty::Bool), ("yes", Ty::Html), ("no", Ty::Html)],
                    Ty::Html,
                    |t| {
                        t.match_(t.param("on"), |m| {
                            m.arm(Pat::True, |t, _| t.param("yes"));
                            m.arm(Pat::False, |t, _| t.param("no"));
                        })
                    },
                )
                .entrypoint("Test", [("on", Ty::Bool)], |t| {
                    t.call("choose", [t.param("on"), t.text("yes"), t.text("no")])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                fn choose@f0(
                  on@v0: Bool,
                  yes@v1: Html,
                  no@v2: Html,
                ) -> Html {
                  let v3: Html = match v0 {
                    true => {
                      v1
                    }
                    false => {
                      v2
                    }
                  }
                  v3
                }
                entrypoint Test@e0(
                  on@v4: Bool,
                ) -> Html {
                  let v5: Html = text("yes")
                  let v6: Html = text("no")
                  let v7: Html = f0(v4, v5, v6)
                  v7
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(v0 /*: boolean */, v1 /*: Html */, v2 /*: Html */) /*: Html */ {
                  const v3s /*: boolean */ = v0;
                  let v3 /*: Html */;
                  if (v3s) {
                    v3 = v1;
                  } else {
                    v3 = v2;
                  }
                  return v3;
                }
                export function entry(s /*: Scope */, args /*: { "on": boolean } */) /*: Html */ {
                  const v4 /*: boolean */ = args["on"];
                  const v5 /*: DomText */ = $.text("yes");
                  const v6 /*: DomText */ = $.text("no");
                  const v7 /*: Html */ = f0(v4, v5, v6);
                  return v7;
                }
            "#]],
        );
    }

    #[test]
    fn pure_lambda_that_gives_html() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    let name = t.param("name");
                    let show = t.lambda([], |t, _| t.escape(name));
                    t.apply(show, [])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                lambda l0[
                  v2: String,
                ]() -> Html {
                  let v1: Html = escape(v2)
                  v1
                }
                entrypoint Test@e0(
                  name@v0: String,
                ) -> Html {
                  let v3: () -> Html = l0[v0]
                  let v4: Html = v3()
                  v4
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v3 /*: Fn<[], Html> */ = ((v2 /*: string */) => () /*: Html */ => {
                    const v1 /*: DomText */ = $.text(v2);
                    return v1;
                  })(v0);
                  const v4 /*: Html */ = v3();
                  return v4;
                }
            "#]],
        );
    }

    #[test]
    fn plain_code_in_render_code_escapes_a_tracked_value() {
        check(
            FlatProgramBuilder::new()
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    let name = t.param("name");
                    t.cell(|t| {
                        t.escape(name);
                        t.int(0)
                    });
                    t.text("hello")
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  name@v0: String,
                ) -> Html {
                  let v3: Tuple[Int, mut ((Int) -> Int) -> Tuple[]] = cell {
                    let v1: Html = escape(v0)
                    let v2: Int = 0
                    v2
                  }
                  let v4: Html = text("hello")
                  v4
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v0 /*: string */ = args["name"];
                  const v3 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.cell(s, 3, () => {
                    const v1 /*: DomText */ = $.text(v0);
                    const v2 /*: number */ = 0;
                    return v2;
                  });
                  const v4 /*: DomText */ = $.text("hello");
                  return v4;
                }
            "#]],
        );
    }

    #[test]
    fn html_that_plain_code_builds() {
        check(
            FlatProgramBuilder::new()
                .function("ignore", [("content", Ty::Html)], Ty::Int, |t| t.int(0))
                .function("show", [("s", Ty::String)], Ty::Html, |t| {
                    t.escape(t.param("s"))
                })
                .function("size", [("s", Ty::String)], Ty::Int, |t| {
                    let shown = t.call("show", [t.param("s")]);
                    let escaped = t.escape(t.param("s"));
                    let a = t.call("ignore", [shown]);
                    let b = t.call("ignore", [escaped]);
                    t.add(NumericType::Int, a, b)
                })
                .entrypoint("Test", [("name", Ty::String)], |t| {
                    t.escape(t.int_to_string(t.call("size", [t.param("name")])))
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                fn ignore@f0(
                  content@v0: Html,
                ) -> Int {
                  let v1: Int = 0
                  v1
                }
                fn show@f1(
                  s@v2: String,
                ) -> Html {
                  let v3: Html = escape(v2)
                  v3
                }
                fn size@f2(
                  s@v4: String,
                ) -> Int {
                  let v5: Html = f1(v4)
                  let v6: Html = escape(v4)
                  let v7: Int = f0(v5)
                  let v8: Int = f0(v6)
                  let v9: Int = int_add(v7, v8)
                  v9
                }
                entrypoint Test@e0(
                  name@v10: String,
                ) -> Html {
                  let v11: Int = f2(v10)
                  let v12: String = int_to_string(v11)
                  let v13: Html = escape(v12)
                  v13
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(v0 /*: Html */) /*: number */ {
                  const v1 /*: number */ = 0;
                  return v1;
                }
                function f1(v2 /*: string */) /*: Html */ {
                  const v3 /*: DomText */ = $.text(v2);
                  return v3;
                }
                function f2(v4 /*: string */) /*: number */ {
                  const v5 /*: Html */ = f1(v4);
                  const v6 /*: DomText */ = $.text(v4);
                  const v7 /*: number */ = f0(v5);
                  const v8 /*: number */ = f0(v6);
                  const v9 /*: number */ = ((v7 + v8) | 0);
                  return v9;
                }
                export function entry(s /*: Scope */, args /*: { "name": string } */) /*: Html */ {
                  const v10 /*: string */ = args["name"];
                  const v11 /*: number */ = f2(v10);
                  const v12 /*: string */ = String(v11);
                  const v13 /*: DomText */ = $.text(v12);
                  return v13;
                }
            "#]],
        );
    }

    #[test]
    fn matches_on_a_field_that_two_variants_have() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Item",
                [
                    ("A", vec![("value", Ty::Bool)]),
                    ("B", vec![("value", Ty::option(Ty::Int))]),
                ],
            )
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .function("count", [("item", Ty::named("Item"))], Ty::Int, |t| {
                    t.match_(t.param("item"), |m| {
                        m.arm(Pat::variant("A", [("value", Pat::True)]), |t, _| t.int(1));
                        m.arm(Pat::variant("A", [("value", Pat::False)]), |t, _| t.int(0));
                        m.arm(
                            Pat::variant("B", [("value", Pat::some(Pat::bind("n")))]),
                            |_, arm| arm.binding("n"),
                        );
                        m.arm(Pat::variant("B", [("value", Pat::None)]), |t, _| t.int(0));
                    })
                })
                .entrypoint("Test", [("item", Ty::named("Item"))], |t| {
                    t.match_(t.param("item"), |m| {
                        m.arm(Pat::variant("A", [("value", Pat::True)]), |t, _| {
                            t.text("A")
                        });
                        m.arm(
                            Pat::variant("B", [("value", Pat::some(Pat::Wildcard))]),
                            |t, _| t.text("B"),
                        );
                        m.arm(Pat::Wildcard, |t, _| {
                            t.escape(t.int_to_string(t.call("count", [t.param("item")])))
                        });
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                fn count@f0(
                  item@v0: Item,
                ) -> Int {
                  let v5: Int = match v0 {
                    Item::A {value: true} => {
                      let v1: Int = 1
                      v1
                    }
                    Item::A {value: false} => {
                      let v2: Int = 0
                      v2
                    }
                    Item::B {value: Some(v3: Int)} => {
                      v3
                    }
                    Item::B {value: None} => {
                      let v4: Int = 0
                      v4
                    }
                  }
                  v5
                }
                entrypoint Test@e0(
                  item@v6: Item,
                ) -> Html {
                  let v12: Html = match v6 {
                    Item::A {value: true} => {
                      let v7: Html = text("A")
                      v7
                    }
                    Item::B {value: Some(_)} => {
                      let v8: Html = text("B")
                      v8
                    }
                    _ => {
                      let v9: Int = f0(v6)
                      let v10: String = int_to_string(v9)
                      let v11: Html = escape(v10)
                      v11
                    }
                  }
                  v12
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_Item = { readonly _tag: "A", readonly "value": boolean } | { readonly _tag: "B", readonly "value": Option<number> }; */
                function f0(v0 /*: T_Item */) /*: number */ {
                  const v5s /*: T_Item */ = v0;
                  let v5 /*: number */;
                  if (v5s._tag === "A") {
                    if (v5s["value"]) {
                      const v1 /*: number */ = 1;
                      v5 = v1;
                    } else {
                      const v2 /*: number */ = 0;
                      v5 = v2;
                    }
                  } else {
                    if (v5s["value"]._tag === "None") {
                      const v4 /*: number */ = 0;
                      v5 = v4;
                    } else {
                      const v3 /*: number */ = v5s["value"].value;
                      v5 = v3;
                    }
                  }
                  return v5;
                }
                export function entry(s /*: Scope */, args /*: { "item": T_Item } */) /*: Html */ {
                  const v6 /*: T_Item */ = args["item"];
                  const v12a0 = () /*: Html */ => {
                    const v12scope /*: Scope */ = $.createArmScope(s, 12, 0);
                    const v7 /*: DomText */ = $.text("A");
                    return v7;
                  };
                  const v12a1 = () /*: Html */ => {
                    const v12scope /*: Scope */ = $.createArmScope(s, 12, 1);
                    const v8 /*: DomText */ = $.text("B");
                    return v8;
                  };
                  const v12a2 = () /*: Html */ => {
                    const v12scope /*: Scope */ = $.createArmScope(s, 12, 2);
                    const v9 /*: number */ = f0(v6);
                    const v10 /*: string */ = String(v9);
                    const v11 /*: DomText */ = $.text(v10);
                    return v11;
                  };
                  const v12s /*: T_Item */ = v6;
                  const v12 /*: Html */ = (
                    v12s._tag === "A" ? (
                      v12s["value"] ? v12a0() :
                      v12a2()
                    ) :
                    v12s["value"]._tag === "None" ? v12a2() :
                    v12a1()
                  );
                  return v12;
                }
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_binds_inside_a_field_it_tests() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Item",
                [
                    ("A", vec![("value", Ty::Bool)]),
                    ("B", vec![("value", Ty::option(Ty::Int))]),
                ],
            )
            .build();
        check(
            FlatProgramBuilder::with_types(types)
                .entrypoint("Test", [("item", Ty::named("Item"))], |t| {
                    t.match_(t.param("item"), |m| {
                        m.arm(Pat::variant("A", [("value", Pat::True)]), |t, _| {
                            t.text("A")
                        });
                        m.arm(
                            Pat::variant("B", [("value", Pat::some(Pat::bind("n")))]),
                            |t, arm| t.escape(t.int_to_string(arm.binding("n"))),
                        );
                        m.arm(Pat::Wildcard, |t, _| t.text("other"));
                    })
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  item@v0: Item,
                ) -> Html {
                  let v6: Html = match v0 {
                    Item::A {value: true} => {
                      let v1: Html = text("A")
                      v1
                    }
                    Item::B {value: Some(v2: Int)} => {
                      let v3: String = int_to_string(v2)
                      let v4: Html = escape(v3)
                      v4
                    }
                    _ => {
                      let v5: Html = text("other")
                      v5
                    }
                  }
                  v6
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_Item = { readonly _tag: "A", readonly "value": boolean } | { readonly _tag: "B", readonly "value": Option<number> }; */
                export function entry(s /*: Scope */, args /*: { "item": T_Item } */) /*: Html */ {
                  const v0 /*: T_Item */ = args["item"];
                  const v6a0 = () /*: Html */ => {
                    const v6scope /*: Scope */ = $.createArmScope(s, 6, 0);
                    const v1 /*: DomText */ = $.text("A");
                    return v1;
                  };
                  const v6a1 = (v2 /*: number */) /*: Html */ => {
                    const v6scope /*: Scope */ = $.createArmScope(s, 6, 1);
                    const v3 /*: string */ = String(v2);
                    const v4 /*: DomText */ = $.text(v3);
                    return v4;
                  };
                  const v6a2 = () /*: Html */ => {
                    const v6scope /*: Scope */ = $.createArmScope(s, 6, 2);
                    const v5 /*: DomText */ = $.text("other");
                    return v5;
                  };
                  const v6s /*: T_Item */ = v0;
                  const v6 /*: Html */ = (
                    v6s._tag === "A" ? (
                      v6s["value"] ? v6a0() :
                      v6a2()
                    ) :
                    v6s["value"]._tag === "None" ? v6a2() :
                    v6a1(v6s["value"].value)
                  );
                  return v6;
                }
            "#]],
        );
    }

    fn check_costs(source: &str, clicks: &[(&str, &str, usize)], expected: Expect) {
        let document_id = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(
            &document_id,
            Document::new(document_id.clone(), source.to_string()),
        );
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let page = TypeName::new(CheapString::new("Test".to_string())).unwrap();
        let (program, pages) = session.compile_flat(Some(&page), None);
        let body = (pages.iter())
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
                (names.iter()).fold(Row::new().with_cell(prefix), |row, name| {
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
                  (next_id..next_id + count).map(fn(id) { Row {id: id, label: "item " + id.to_string()} })
                }

                fn swap(rows: Array[Row], a: Int, b: Int) -> Array[Row] {
                  rows.enumerate().map(fn(p) {
                    match p {
                      (i, row) => match i == a {
                        true => rows.get(b).unwrap_or(row),
                        false => match i == b {
                          true => rows.get(a).unwrap_or(row),
                          false => row,
                        },
                      },
                    }
                  })
                }

                page Test {
                  fn body() -> Html {
                    let (store, set_store) = state!(Store {rows: [], next_id: 1});
                    let (selected, set_selected) = state!(0);
                    let create_10 = mut fn() {
                      set_store(fn(s) { Store {rows: build(s.next_id, 10), next_id: s.next_id + 10} })
                    };
                    let create_1000 = mut fn() {
                      set_store(fn(s) { Store {rows: build(s.next_id, 1000), next_id: s.next_id + 1000} })
                    };
                    let append_10 = mut fn() {
                      set_store(fn(s) {
                        Store {rows: s.rows.concat(build(s.next_id, 10)), next_id: s.next_id + 10}
                      })
                    };
                    let update = mut fn() {
                      set_store(fn(s) {
                        Store {
                          ...s,
                          rows: s.rows.enumerate().map(fn(p) {
                            match p {
                              (i, row) => match i == 0 {
                                true => Row {...row, label: row.label + " !!!"},
                                false => row,
                              },
                            }
                          }),
                        }
                      })
                    };
                    let keep = mut fn() { set_store(fn(s) { s }) };
                    let clear = mut fn() { set_store(fn(s) { Store {...s, rows: []} }) };
                    let swap_rows = mut fn() {
                      set_store(fn(s) { Store {...s, rows: swap(s.rows, 1, s.rows.len() - 2)} })
                    };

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
                                <a on:click={mut fn() { set_selected(fn(_) { row.id }) }}>
                                  {row.label}
                                </a>
                              </td>
                              <td class="col-md-1">
                                <a on:click={mut fn() {
                                  set_store(fn(s) {
                                    Store {...s, rows: s.rows.filter(fn(r) { r.id != row.id })}
                                  })
                                }}>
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
                mount                     472       33448      283        +290     +20936      +104       +24
                create 10 rows           2940      192595     1374       +1883    +124992      +630      +200
                replace 10 rows          2864      186493     1318        +326     +20088      +113       +50
                select 2nd row             44        2829       21          +5       +432        +1        +0
                update 1st row            194       10921       74          +2       +128        +1        +0
                set same store             27        1613       16          +0         +0        +0        +0
                swap 2nd and 2nd-last     195       10485       73          +0         +0        +0        +0
                remove 4th row            156        8629       60        -500     -31320      -170       -70
                append 10 rows           2942      190669     1355       +1822    +120088      +611      +200
                clear                      58        3605       16       -3468    -228552     -1160      -380
                create 1000 rows       279999    18271555   127117     +182005  +12026632    +61000    +20000
                replace 1000 rows      280068    18277981   127104      +32000   +1973504    +11000     +5000
                select 2nd row             44        2829       35          +5     +17104        +1        +0
                update 1st row           9101      470127      180          +0         +0        +0        +0
                set same store             27        1613       16          +0         +0        +0        +0
                swap 2nd and 2nd-last    9105      469845      180          +0         +0        +0        +0
                remove 4th row           6094      349085      162      -32182   -1955408    -11061     -5020
                append 10 rows           8890      531665     1445       +1820    +119600      +610      +200
                clear                      58        3605       16     -183648  -12110536    -61550    -20180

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
                  fn body() -> Html {
                    let (store, set_store) = state!(Store {items: [], count: 0});
                    let create = mut fn() {
                      set_store(fn(s) {
                        Store {
                          ...s,
                          items: (1..=1000).map(fn(id) { Item {id: id, label: "item " + id.to_string()} }),
                        }
                      })
                    };
                    let bump = mut fn() { set_store(fn(s) { Store {...s, count: s.count + 1} }) };
                    let copy = mut fn() {
                      set_store(fn(s) { Store {...s, items: s.items.filter(fn(item) { item.id > 0 })} })
                    };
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
                mount                361       24714      197        +232     +16304       +81       +22
                create 1000 items  63989     3963312    29119      +48022   +3067152    +17008     +6000
                bump count            37        2591       16          +0         +0        +0        +0
                bump count            37        2591       16          +0         +0        +0        +0
                copy items          6094      349253      162          +6       +360        +3        +0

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
                  fn body() -> Html {
                    let (count, set_count) = state!(0);
                    let bump = mut fn() { set_count(fn(c) { c + 1 }) };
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
                mount   7512      519659     4363       +3302    +243536     +1137      +207
                bump     138        6773       31          +5      +2504        +2        +0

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
                  fn body() -> Html {
                    let (pair, set_pair) = state!(Some((0, 0)));
                    let (label, _) = state!("a");
                    let (count, set_count) = state!(0);
                    let bump_first = mut fn() {
                      set_pair(fn(p) {
                        match p {
                          Some((a, b)) => Some((a + 1, b)),
                          None => None,
                        }
                      })
                    };
                    let bump_count = mut fn() { set_count(fn(c) { c + 1 }) };
                    let show = render fn() -> Html {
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
                mount    661       41796      343        +467     +30752      +161       +53
                first     54        3807       17          +5       +280        +2        +0
                count     43        3263       16          +0         +0        +0        +0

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
                  fn body() -> Html {
                    let rows = (1..=1000).map(fn(id) { Row {id: id, label: "item " + id.to_string()} });
                    let (start, set_start) = state!(0);
                    let forward_1 = mut fn() { set_start(fn(s) { s + 1 }) };
                    let forward_10 = mut fn() { set_start(fn(s) { s + 10 }) };
                    let forward_100 = mut fn() { set_start(fn(s) { s + 100 }) };
                    let backward_10 = mut fn() { set_start(fn(s) { s - 10 }) };
                    let backward_1 = mut fn() { set_start(fn(s) { s - 1 }) };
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
                mount        12048      719698     3195       +7799    +511888     +2691      +621
                forward 1      750       43061      148         +15       +880        +7        +0
                forward 10    1203       71837      406          +0         +0        +0        +0
                forward 100   5859      365965     2964          +0      +1024        +0        +0
                backward 10   1208       74581      412          +0         +0        +0        +0
                backward 1     741       47277      153          +0         +0        +0        +0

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
                  fn body() -> Html {
                    let (rows, set_rows) = state!((1..=100).map(fn(id) { Row {id: id, level: None} }));
                    let raise_first = mut fn() {
                      set_rows(fn(rs) {
                        rs.map(fn(row) {
                          match row.id == 1 {
                            true => Row {...row, level: raise(row.level)},
                            false => row,
                          }
                        })
                      })
                    };
                    let raise_all = mut fn() {
                      set_rows(fn(rs) { rs.map(fn(row) { Row {...row, level: raise(row.level)} }) })
                    };
                    let reset_all = mut fn() {
                      set_rows(fn(rs) { rs.map(fn(row) { Row {...row, level: None} }) })
                    };
                    let badge = render fn(id: Int) -> Html {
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
                mount            29649     1785740    12850      +21823   +1374864     +7578     +2618
                raise first        794       45999      156         +42      +2624       +15        +3
                raise all         9121      530725     3010       +2573    +152992      +792      +297
                raise all again   2290      169573      517          +0         +0        +0        +0
                reset all         5888      347757     1623       -2600    -149600      -800      -300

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
