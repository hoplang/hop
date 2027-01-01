use std::collections::HashMap;
use std::fmt::Write as _;

use crate::display::join;
use crate::hop::typing::{CaseVar, Decision, Literal, NumericType, compile_decision_tree};
use crate::ir::flat_program::{
    ArrayLoopKind, FlatArrayLoop, FlatBinding, FlatBlock, FlatMatch, FlatOp, FlatOptionMap,
    FlatProgram, OptionMapKind,
};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::marker_kind::MarkerKind;
use crate::ir::value_id::ValueId;
use crate::symbols::field_name::FieldName;

use super::analysis::{Analysis, Computation, LoopKind, MatchKind, analyze};
use super::printer::Printer;
use super::template;
use super::types;

pub fn emit(program: &FlatProgram) -> String {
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
    types::write_type_declarations(program, &mut out);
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
                let typ = types::type_to_string(&parameter.binder.typ, reactive);
                format!("{} /*: {typ} */", parameter.binder.var)
            }));
        out.line(format!(
            "function f{}({}) /*: {} */ {{",
            function.function.id,
            join(parameters, ", "),
            types::type_to_string(&function.return_type, reactive)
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
                .map(|capture| types::type_to_string(&capture.typ, true)),
            ", ",
        );
        let mut parameters = String::new();
        for p in &lambda.parameters {
            write!(
                parameters,
                ", {} /*: {} */",
                p.var,
                types::type_to_string(&p.typ, true)
            )
            .unwrap();
        }
        out.line(format!(
            "function {}(s /*: Scope */, [{names}] /*: Readonly<[{captures}]> */{parameters}) /*: {} */ {{",
            lambda.id,
            types::type_to_string(&lambda.return_type, true)
        ));
        out.nest(|out| {
            write_block(out, program, &analysis, Some("s"), &lambda.body, "return");
        });
        out.line("}");
    }
    out.finish()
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
        FlatType::Data(typ) if folded => format!("() => {}", types::data_type_to_string(typ)),
        typ => types::type_to_string(typ, analysis.reactivity.is_tracked(var)),
    };
    let binder = format!("{var} /*: {annotation} */");
    match &binding.op {
        FlatOp::Data(op) => {
            out.line(format!(
                "const {binder} = {};",
                lift(data_op(&|var| read(analysis, var), op))
            ));
        }
        FlatOp::Call(id, args) | FlatOp::Island(id, args) => {
            let code = match analysis.types.is_render_function(*id) {
                true => {
                    let scope = scope.expect("render code has a scope");
                    let mut args_text = String::new();
                    for arg in args {
                        write!(args_text, ", {}", tracked(analysis, *arg)).unwrap();
                    }
                    format!(
                        "f{id}($.createCallScope({scope}, {}){args_text})",
                        var.index()
                    )
                }
                false => {
                    let args = join(args.iter().map(|arg| read(analysis, *arg)), ", ");
                    lift(format!("f{id}({args})"))
                }
            };
            let code = match (&binding.op, analysis.templates.part(var)) {
                (FlatOp::Island(..), None) => format!("$.island({code})"),
                _ => code,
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
                .map(|p| format!("{} /*: {} */", p.var, types::type_to_string(&p.typ, false)));
            let arrow = format!(
                "({}) /*: {} */ => {{",
                join(parameters, ", "),
                types::type_to_string(&lambda.return_type, false)
            );
            let (head, tail) = match lambda.captures.is_empty() {
                true => (arrow, "}".to_string()),
                false => {
                    let names = lambda.captures.iter().map(|c| {
                        format!("{} /*: {} */", c.var, types::type_to_string(&c.typ, false))
                    });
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
            let mut args_text = String::new();
            for arg in args {
                write!(args_text, ", {}", tracked(analysis, *arg)).unwrap();
            }
            let apply = if html { "$.applyHtml" } else { "$.apply" };
            let closure = tracked(analysis, *closure);
            out.line(format!(
                "const {binder} = {apply}({scope}, {}, {closure}{args_text});",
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
                        OptionMapKind::Map => (
                            format!("$.optionMap({subject}, "),
                            types::data_type_to_string(inner),
                        ),
                        OptionMapKind::AndThen => (
                            format!("$.optionAndThen({subject}, "),
                            types::data_type_to_string(option),
                        ),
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
                            (format!("{array}.map("), types::data_type_to_string(result))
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
                types::data_type_to_string(&loop_var.typ)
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
        FlatOp::ArrayFold(fold) => {
            let FlatType::Data(result) = &binding.binder.typ else {
                unreachable!("a fold gives data");
            };
            let head = format!(
                "{}.reduce(({} /*: {} */, {} /*: {} */) /*: {} */ => {{",
                read(analysis, fold.array),
                fold.acc.var,
                types::data_type_to_string(&fold.acc.typ),
                fold.var.var,
                types::data_type_to_string(&fold.var.typ),
                types::data_type_to_string(result)
            );
            let init = read(analysis, fold.init);
            let (head, tail) = match computation {
                Some(_) if folded => (
                    format!("const {binder} = () => {head}"),
                    format!("}}, {init});"),
                ),
                Some(_) => (
                    format!(
                        "const {binder} = $.memo({}, [{}], () => {head}",
                        scope.expect("render code has a scope"),
                        sources()
                    ),
                    format!("}}, {init}));"),
                ),
                None => (format!("const {binder} = {head}"), format!("}}, {init});")),
            };
            out.line(head);
            out.nest(|out| write_block(out, program, analysis, None, &fold.body, "return"));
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
        FlatOp::State(initial) => {
            out.line(format!(
                "const {binder} = $.state({}, {}, {});",
                scope.expect("render code has a scope"),
                var.index(),
                read(analysis, *initial)
            ));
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
        FlatOp::KeydownListener(handler) => {
            out.line(format!(
                "$.keydownListener({}, {handler});",
                scope.expect("render code has a scope")
            ));
            out.line(format!("const {binder} = [];"));
        }
        FlatOp::HtmlText(_)
        | FlatOp::HtmlSlot(_)
        | FlatOp::HtmlSeparator
        | FlatOp::HtmlEscape(_)
        | FlatOp::HtmlConcat(_)
        | FlatOp::HtmlElement(_)
        | FlatOp::HtmlFor(_)
            if scope.is_none() =>
        {
            unreachable!("only render code binds Html")
        }
        FlatOp::HtmlText(_)
        | FlatOp::HtmlSlot(_)
        | FlatOp::HtmlSeparator
        | FlatOp::HtmlEscape(_)
        | FlatOp::HtmlConcat(_)
        | FlatOp::HtmlElement(_)
            if analysis.templates.part(var).is_some() => {}
        FlatOp::HtmlText(text) => {
            out.line(format!(
                "const {var} /*: () => DomText */ = $.lazy(() => $.text({}));",
                js_string(text.as_str())
            ));
        }
        FlatOp::HtmlEscape(string) if analysis.reactivity.is_tracked(*string) => {
            let scope = scope.expect("render code has a scope");
            out.line(format!(
                "const {var} /*: () => DomText */ = $.lazy(() => {{"
            ));
            out.nest(|out| {
                out.line(format!(
                    "const {var} /*: DomText */ = $.text($.read({string}));"
                ));
                out.line(format!(
                    "$.effect({scope}, [{string}], () => {{ {var}.data = $.read({string}); }});"
                ));
                out.line(format!("return {var};"));
            });
            out.line("});");
        }
        FlatOp::HtmlEscape(string) => {
            let string = read(analysis, *string);
            out.line(format!(
                "const {var} /*: () => DomText */ = $.lazy(() => $.text({string}));"
            ));
        }
        FlatOp::HtmlConcat(parts) => {
            out.line(format!("const {binder} = [{}];", join(parts, ", ")));
        }
        FlatOp::HtmlSlot(content) => out.line(format!("const {binder} = $.slot({content});")),
        FlatOp::HtmlSeparator => out.line(format!(
            "const {var} /*: () => DomComment */ = $.lazy(() => $.comment({}));",
            js_string(MarkerKind::Separator.data())
        )),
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
                        types::data_type_to_string(&binder.typ),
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
    let result = types::type_to_string(typ, scope.is_some());
    let patterns: Vec<_> = match_.arms.iter().map(|arm| arm.pattern.clone()).collect();
    let subject_type = analysis.types.data_type(match_.subject).clone();
    let subject_annotation = types::data_type_to_string(&subject_type);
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
                            Some((Vec::new(), Some(data_op(&|var| read(analysis, var), op))))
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
                    binds.iter().map(|binder| {
                        format!("Tracked<{}>", types::data_type_to_string(&binder.typ))
                    }),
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
                let parameters = binds.iter().map(|binder| {
                    format!(
                        "{} /*: {} */",
                        binder.var,
                        types::data_type_to_string(&binder.typ)
                    )
                });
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
        Decision::SwitchLiteral {
            cases, fallback, ..
        } => {
            for case in cases {
                count_leaves(&case.body, leaves);
            }
            count_leaves(fallback, leaves);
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
                    types::data_type_to_string(&binder.typ),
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
        Decision::SwitchLiteral {
            variable,
            cases,
            fallback,
        } => {
            let path = paths[&variable.id].clone();
            for (index, case) in cases.iter().enumerate() {
                let literal = match &case.literal {
                    Literal::Int(value) => value.to_string(),
                    Literal::String(value) => js_string(value.as_str()),
                };
                match index {
                    0 => out.line(format!("if ({path} === {literal}) {{")),
                    _ => out.line(format!("}} else if ({path} === {literal}) {{")),
                }
                nested(out, &case.body, paths);
            }
            out.line("} else {");
            nested(out, fallback, paths);
            out.line("}");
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
        Decision::SwitchLiteral {
            variable,
            cases,
            fallback,
        } => {
            let path = paths[&variable.id].clone();
            for case in cases {
                let literal = match &case.literal {
                    Literal::Int(value) => value.to_string(),
                    Literal::String(value) => js_string(value.as_str()),
                };
                let test = format!("{path} === {literal}");
                branch(&mut lines, test, tree(&case.body, binders, paths, leaf));
            }
            lines.extend(tree(fallback, binders, paths, leaf));
        }
    }
    lines
}

pub(crate) fn data_op(read: &dyn Fn(ValueId) -> String, op: &IrDataOp) -> String {
    let r = |var: &ValueId| read(*var);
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
            format!("[{}]", join(elements.iter().map(r), ", "))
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
            let mut parts_text = String::new();
            for part in parts {
                write!(parts_text, " + {}", r(part)).unwrap();
            }
            format!("(\"\"{parts_text})")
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
        IrDataOp::StringStartsWith(a, b) => format!("{}.startsWith({})", r(a), r(b)),
        IrDataOp::StringEndsWith(a, b) => format!("{}.endsWith({})", r(a), r(b)),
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
        IrDataOp::StringLength(a) => format!("$.stringLength({})", r(a)),
        IrDataOp::StringSlice(a, b, c) => {
            format!("$.stringSlice({}, {}, {})", r(a), r(b), r(c))
        }
        IrDataOp::FloatToInt(a) => format!("$.floatToInt({})", r(a)),
        IrDataOp::IntToFloat(a) => r(a),
        IrDataOp::FieldAccess(a, field) => format!("{}[{}]", r(a), js_string(field.as_str())),
        IrDataOp::TupleIndex(a, index) => format!("{}[{index}]", r(a)),
    }
}

pub(crate) fn js_string(text: &str) -> String {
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

    use crate::ir::flat_program_generator::random_program_with_test_page;
    use crate::ir::flat_to_js::{island_module, island_program, should_inline};
    use crate::ir::optimize_flat;
    use crate::ir::{inline_function_calls, insert_html_markers};
    use crate::session::Session;
    use crate::symbols::type_name::TypeName;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    const MAX_SEED_BYTES: u32 = 16_384;

    fn typecheck(program: &FlatProgram) -> Result<(), String> {
        let dir = tempfile::TempDir::new().unwrap();
        let js = emit(program);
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
            let flat = insert_html_markers(random_program_with_test_page(u));
            let flat = if optimize { optimize_flat(flat) } else { flat };
            if let Err(errors) = typecheck(&flat) {
                let js = emit(&flat);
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
        let ir_page = pages
            .iter()
            .find(|ir_page| ir_page.name == page)
            .expect("the program compiles the page");
        let (client, islands) =
            island_program(insert_html_markers(program), ir_page).expect("the page has islands");
        let client = inline_function_calls(client, should_inline);
        let js = island_module(client.clone(), &islands);
        expected.assert_eq(&format!("-- flat --\n{client}\n-- js --\n{js}"));
    }

    #[test]
    fn an_interval_passes_its_scope_site_period_and_handler() {
        check(
            indoc! {r#"
                state fn counter(step: Int) -> Int {
                  let (x, set_x) = create_state(1);
                  create_interval(1000, mut || set_x(|old| old + step));
                  x
                }

                page Test() {
                  state fn body() -> Html {
                    let (period, set_period) = create_state(100);
                    let (on, set_on) = create_state(false);
                    match on {
                      true => create_interval(period, mut || set_period(|curr| curr * 2)),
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
                  step@v31: Int,
                ) -> Int {
                  let v32: Int = 1
                  let v33: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v32)
                  let v34: Int = tuple_index(v33, 0)
                  let v35: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v33, 1)
                  let v36: Int = 1000
                  let v44: MutFn[Tuple[]] = l5[v31, v35]
                  let v45: Tuple[] = interval(v36, v44)
                  v34
                }
                state fn body@f1() -> Html {
                  let v0: Int = 100
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v1, 1)
                  let v4: Bool = false
                  let v5: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = state(v4)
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
                  let v24: MutFn[PointerEvent, Tuple[]] = l3[v7]
                  let v25: Int = f0(v2)
                  let v26: String = int_to_string(v25)
                  let v27: Html = escape(v26)
                  let v28: Html = concat(v27)
                  let v29: Html = element("button", {}, v28) on_click v24
                  v29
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
                  v18: PointerEvent,
                ) -> Tuple[] {
                  let v21: Fn[Bool, Bool] = l2[]
                  let v22: Tuple[] = v23(v21)
                  v22
                }
                lambda l4[
                  v39: Int,
                ](
                  v37: Int,
                ) -> Int {
                  let v38: Int = int_add(v37, v39)
                  v38
                }
                mut lambda l5[
                  v42: Int,
                  v43: MutFn[Fn[Int, Int], Tuple[]],
                ]() -> Tuple[] {
                  let v40: Fn[Int, Int] = l4[v42]
                  let v41: Tuple[] = v43(v40)
                  v41
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                function f0(s /*: Scope */, v31 /*: Tracked<number> */) /*: Tracked<number> */ {
                  const v32 /*: number */ = 1;
                  const v33 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 33, v32);
                  const v34 /*: Tracked<number> */ = $.memo(s, [v33], () => $.read(v33)[0]);
                  const v35 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v33)[1];
                  const v36 /*: number */ = 1000;
                  const v44 /*: Tracked<Fn<[], Readonly<[]>>> */ = $.memo(s, [v31], () => ((v42 /*: number */, v43 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => () /*: Readonly<[]> */ => {
                    const v40 /*: Fn<[number], number> */ = ((v39 /*: number */) => (v37 /*: number */) /*: number */ => {
                      const v38 /*: number */ = ((v37 + v39) | 0);
                      return v38;
                    })(v42);
                    const v41 /*: Readonly<[]> */ = v43(v40);
                    return v41;
                  })($.read(v31), v35));
                  $.interval(s, 45, v36, v44);
                  const v45 /*: Readonly<[]> */ = [];
                  return v34;
                }
                function f1(s /*: Scope */) /*: Html */ {
                  const v0 /*: number */ = 100;
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 1, v0);
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v3 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v1)[1];
                  const v4 /*: boolean */ = false;
                  const v5 /*: Tracked<Readonly<[boolean, Fn<[Fn<[boolean], boolean>], Readonly<[]>>]>> */ = $.state(s, 5, v4);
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
                  const v24 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = ((v23 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */) => (v18 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v21 /*: Fn<[boolean], boolean> */ = (v19 /*: boolean */) /*: boolean */ => {
                      const v20 /*: boolean */ = (!v19);
                      return v20;
                    };
                    const v22 /*: Readonly<[]> */ = v23(v21);
                    return v22;
                  })(v7);
                  const v25 /*: Tracked<number> */ = f0($.createCallScope(s, 25), v2);
                  const v26 /*: () => string */ = () => String($.read(v25));
                  const v29 /*: () => DomElement */ = $.lazy(() => {
                    const v29 /*: DomElement */ = t0();
                    $.onClick(v29, v24);
                    $.effect(s, [v25], (last /*: string | void */) => {
                      const next = v26();
                      if (next !== last) $.setText(v29, next);
                      return next;
                    });
                    return v29;
                  });
                  return v29;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f1(s),
                };
            "#]],
        );
    }

    #[test]
    fn an_input_sets_its_checked_as_a_property() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let (done, set_done) = create_state(false);
                    <div>
                      <input type="checkbox" checked={done} on:input={mut |event| set_done(|_| event.target_checked)}/>
                      <input type="checkbox" checked={true}/>
                      <input type="checkbox"/>
                    </div>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0() -> Html {
                  let v0: Bool = false
                  let v1: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = state(v0)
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
                lambda l0[
                  v8: InputEvent,
                ](
                  v6: Bool,
                ) -> Bool {
                  let v7: Bool = v8.target_checked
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

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_InputEvent = { readonly "data": Option<string>, readonly "input_type": string, readonly "is_composing": boolean, readonly "target_value": string, readonly "target_checked": boolean }; */
                const t0 /*: () => DomElement */ = $.template(["div", [], [["input", ["type", "checkbox"], []], ["input", ["type", "checkbox"], []], ["input", ["type", "checkbox"], []]]]);
                function f0(s /*: Scope */) /*: Html */ {
                  const v0 /*: boolean */ = false;
                  const v1 /*: Tracked<Readonly<[boolean, Fn<[Fn<[boolean], boolean>], Readonly<[]>>]>> */ = $.state(s, 1, v0);
                  const v2 /*: () => boolean */ = () => $.read(v1)[0];
                  const v3 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */ = $.read(v1)[1];
                  const v4 /*: string */ = "checkbox";
                  const v12 /*: Fn<[T_InputEvent], Readonly<[]>> */ = ((v11 /*: Fn<[Fn<[boolean], boolean>], Readonly<[]>> */) => (v5 /*: T_InputEvent */) /*: Readonly<[]> */ => {
                    const v9 /*: Fn<[boolean], boolean> */ = ((v8 /*: T_InputEvent */) => (v6 /*: boolean */) /*: boolean */ => {
                      const v7 /*: boolean */ = v8["target_checked"];
                      return v7;
                    })(v5);
                    const v10 /*: Readonly<[]> */ = v11(v9);
                    return v10;
                  })(v3);
                  const v14 /*: string */ = "checkbox";
                  const v15 /*: boolean */ = true;
                  const v17 /*: string */ = "checkbox";
                  const v20 /*: () => DomElement */ = $.lazy(() => {
                    const v20 /*: DomElement */ = t0();
                    const v13 = v20.firstChild;
                    ASSERT(v13 instanceof Element && v13.localName === "input", "a clone has the shape of its template");
                    const v16 = v13.nextSibling;
                    ASSERT(v16 instanceof Element && v16.localName === "input", "a clone has the shape of its template");
                    $.effect(s, [v1], (last /*: boolean | void */) => {
                      const next = v2();
                      if (next !== last) $.setChecked(v13, next);
                      return next;
                    });
                    $.onInput(v13, v12);
                    $.setChecked(v16, v15);
                    return v20;
                  });
                  return v20;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn an_input_sets_its_value_as_a_property() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let (text, set_text) = create_state("A");
                    <div>
                      <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                      <input value="B"/>
                      <input/>
                      <button on:click={mut |_| set_text(|_| "")}>clear</button>
                    </div>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0() -> Html {
                  let v0: String = "A"
                  let v1: Tuple[String, MutFn[Fn[String, String], Tuple[]]] = state(v0)
                  let v2: String = tuple_index(v1, 0)
                  let v3: MutFn[Fn[String, String], Tuple[]] = tuple_index(v1, 1)
                  let v11: MutFn[InputEvent, Tuple[]] = l1[v3]
                  let v12: Html = element("input", {}) value v2 on_input v11
                  let v13: String = "B"
                  let v14: Html = element("input", {}) value v13
                  let v15: Html = element("input", {})
                  let v22: MutFn[PointerEvent, Tuple[]] = l3[v3]
                  let v23: Html = text("clear")
                  let v24: Html = concat(v23)
                  let v25: Html = element("button", {}, v24) on_click v22
                  let v26: Html = concat(v12, v14, v15, v25)
                  let v27: Html = element("div", {}, v26)
                  v27
                }
                lambda l0[
                  v7: InputEvent,
                ](
                  v5: String,
                ) -> String {
                  let v6: String = v7.target_value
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
                  v16: PointerEvent,
                ) -> Tuple[] {
                  let v19: Fn[String, String] = l2[]
                  let v20: Tuple[] = v21(v19)
                  v20
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_InputEvent = { readonly "data": Option<string>, readonly "input_type": string, readonly "is_composing": boolean, readonly "target_value": string, readonly "target_checked": boolean }; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["div", [], [["input", [], []], ["input", [], []], ["input", [], []], ["button", [], ["clear"]]]]);
                function f0(s /*: Scope */) /*: Html */ {
                  const v0 /*: string */ = "A";
                  const v1 /*: Tracked<Readonly<[string, Fn<[Fn<[string], string>], Readonly<[]>>]>> */ = $.state(s, 1, v0);
                  const v2 /*: () => string */ = () => $.read(v1)[0];
                  const v3 /*: Fn<[Fn<[string], string>], Readonly<[]>> */ = $.read(v1)[1];
                  const v11 /*: Fn<[T_InputEvent], Readonly<[]>> */ = ((v10 /*: Fn<[Fn<[string], string>], Readonly<[]>> */) => (v4 /*: T_InputEvent */) /*: Readonly<[]> */ => {
                    const v8 /*: Fn<[string], string> */ = ((v7 /*: T_InputEvent */) => (v5 /*: string */) /*: string */ => {
                      const v6 /*: string */ = v7["target_value"];
                      return v6;
                    })(v4);
                    const v9 /*: Readonly<[]> */ = v10(v8);
                    return v9;
                  })(v3);
                  const v13 /*: string */ = "B";
                  const v22 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = ((v21 /*: Fn<[Fn<[string], string>], Readonly<[]>> */) => (v16 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v19 /*: Fn<[string], string> */ = (v17 /*: string */) /*: string */ => {
                      const v18 /*: string */ = "";
                      return v18;
                    };
                    const v20 /*: Readonly<[]> */ = v21(v19);
                    return v20;
                  })(v3);
                  const v27 /*: () => DomElement */ = $.lazy(() => {
                    const v27 /*: DomElement */ = t0();
                    const v12 = v27.firstChild;
                    ASSERT(v12 instanceof Element && v12.localName === "input", "a clone has the shape of its template");
                    const v14 = v12.nextSibling;
                    ASSERT(v14 instanceof Element && v14.localName === "input", "a clone has the shape of its template");
                    const v15 = v14.nextSibling;
                    ASSERT(v15 instanceof Element && v15.localName === "input", "a clone has the shape of its template");
                    const v25 = v15.nextSibling;
                    ASSERT(v25 instanceof Element && v25.localName === "button", "a clone has the shape of its template");
                    $.effect(s, [v1], (last /*: string | void */) => {
                      const next = v2();
                      if (next !== last) $.setValue(v12, next);
                      return next;
                    });
                    $.onInput(v12, v11);
                    $.setValue(v14, v13);
                    $.onClick(v25, v22);
                    return v27;
                  });
                  return v27;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn text() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    <>hello</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0() -> Html {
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
                function f0(s /*: Scope */) /*: Html */ {
                  const v0 /*: () => DomText */ = $.lazy(() => $.text("hello"));
                  const v1 /*: Html */ = [v0];
                  return v1;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn element_with_text() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    <p>hello</p>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0() -> Html {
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
                function f0(s /*: Scope */) /*: Html */ {
                  const v2 /*: () => DomElement */ = $.lazy(() => {
                    const v2 /*: DomElement */ = t0();
                    return v2;
                  });
                  return v2;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn escaped_parameter() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  state fn body() -> Html {
                    <>{name}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<string> */) /*: Html */ {
                  const v1 /*: () => DomText */ = $.lazy(() => {
                    const v1 /*: DomText */ = $.text($.read(v0));
                    $.effect(s, [v0], () => { v1.data = $.read(v0); });
                    return v1;
                  });
                  const v2 /*: Html */ = [v1];
                  return v2;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[string]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn escaped_int_literal() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    <>{1.to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0() -> Html {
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
                function f0(s /*: Scope */) /*: Html */ {
                  const v0 /*: number */ = 1;
                  const v1 /*: string */ = String(v0);
                  const v2 /*: () => DomText */ = $.lazy(() => $.text(v1));
                  const v3 /*: Html */ = [v2];
                  return v3;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn concatenated_string() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  state fn body() -> Html {
                    <>{"Hello, ".concat(name)}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<string> */) /*: Html */ {
                  const v1 /*: string */ = "Hello, ";
                  const v2 /*: Tracked<string> */ = $.memo(s, [v0], () => ("" + v1 + $.read(v0)));
                  const v3 /*: () => DomText */ = $.lazy(() => {
                    const v3 /*: DomText */ = $.text($.read(v2));
                    $.effect(s, [v2], () => { v3.data = $.read(v2); });
                    return v3;
                  });
                  const v4 /*: Html */ = [v3];
                  return v4;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[string]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn svg_elements_are_marked_and_spell_attributes_as_the_dom_does() {
        check(
            indoc! {r#"
                page Test(d: String, length: String) {
                  state fn body() -> Html {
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
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<string> */, v1 /*: Tracked<string> */) /*: Html */ {
                  const v2 /*: string */ = "a";
                  const v3 /*: string */ = "0 0 10 10";
                  const v9 /*: () => DomElement */ = $.lazy(() => {
                    const v9 /*: DomElement */ = t0();
                    const v7 = v9.firstChild;
                    ASSERT(v7 instanceof Element && v7.localName === "svg", "a clone has the shape of its template");
                    const v5 = v7.firstChild;
                    ASSERT(v5 instanceof Element && v5.localName === "path", "a clone has the shape of its template");
                    $.effect(s, [v0], () => { v5.setAttribute("d", $.read(v0)); });
                    $.effect(s, [v1], () => { v5.setAttribute("pathLength", $.read(v1)); });
                    return v9;
                  });
                  return v9;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[string, string]> */) /*: Html */ => f0(s, $.constant(args[0]), $.constant(args[1])),
                };
            "#]],
        );
    }

    #[test]
    fn element_with_attributes() {
        check(
            indoc! {r#"
                page Test(title: String, disabled: Bool) {
                  state fn body() -> Html {
                    <button class="link" title={title} disabled={disabled}>Home</button>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<string> */, v1 /*: Tracked<boolean> */) /*: Html */ {
                  const v2 /*: string */ = "link";
                  const v5 /*: () => DomElement */ = $.lazy(() => {
                    const v5 /*: DomElement */ = t0();
                    $.effect(s, [v0], () => { v5.setAttribute("title", $.read(v0)); });
                    $.effect(s, [v1], () => { v5.toggleAttribute("disabled", $.read(v1)); });
                    return v5;
                  });
                  return v5;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[string, boolean]> */) /*: Html */ => f0(s, $.constant(args[0]), $.constant(args[1])),
                };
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
                  state fn body() -> Html {
                    <Greeting name={name}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Greeting@f0(
                  name@v4: String,
                ) -> Html {
                  let v5: Html = escape(v4)
                  let v6: Html = concat(v5)
                  let v7: Html = element("p", {}, v6)
                  v7
                }
                state fn body@f1(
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
                function f0(s /*: Scope */, v4 /*: Tracked<string> */) /*: Html */ {
                  const v7 /*: () => DomElement */ = $.lazy(() => {
                    const v7 /*: DomElement */ = t0();
                    $.effect(s, [v4], () => { $.setText(v7, $.read(v4)); });
                    return v7;
                  });
                  return v7;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<string> */) /*: Html */ {
                  const v1 /*: Html */ = f0($.createCallScope(s, 1), v0);
                  return v1;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[string]> */) /*: Html */ => f1(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn match_on_bool() {
        check(
            indoc! {r#"
                page Test(enabled: Bool) {
                  state fn body() -> Html {
                    match enabled {
                      true => <>on</>,
                      false => <>off</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<boolean> */) /*: Html */ {
                  const v5a0 = (v5scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v1 /*: () => DomText */ = $.lazy(() => $.text("on"));
                    const v2 /*: Html */ = [v1];
                    return v2;
                  };
                  const v5a1 = (v5scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v3 /*: () => DomText */ = $.lazy(() => $.text("off"));
                    const v4 /*: Html */ = [v3];
                    return v4;
                  };
                  const v5 /*: Html */ = $.matchHtml(s, 5, [v0], () => {
                    const v5s /*: boolean */ = $.read(v0);
                    return (
                      v5s ? $.arm(0, v5a0, []) :
                      $.arm(1, v5a1, [])
                    );
                  });
                  return v5;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[boolean]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn match_in_render_code_that_gives_data() {
        check(
            indoc! {r#"
                fn Label(enabled: Bool, name: String) -> Html {
                  let label = match enabled {
                    true => "on ".concat(name),
                    false => "off",
                  };
                  <>{label}</>
                }

                page Test(enabled: Bool, name: String) {
                  state fn body() -> Html {
                    <Label enabled={enabled} name={name}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Label@f0(
                  enabled@v6: Bool,
                  name@v7: String,
                ) -> Html {
                  let v11: String = match v6 {
                    true => {
                      let v8: String = "on "
                      let v9: String = string_concat(v8, v7)
                      v9
                    }
                    false => {
                      let v10: String = "off"
                      v10
                    }
                  }
                  let v12: Html = escape(v11)
                  let v13: Html = concat(v12)
                  v13
                }
                state fn body@f1(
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
                function f0(s /*: Scope */, v6 /*: Tracked<boolean> */, v7 /*: Tracked<string> */) /*: Html */ {
                  const v11 /*: Tracked<string> */ = $.memo(s, [v6, v7], () => {
                    const v11s /*: boolean */ = $.read(v6);
                    let v11 /*: string */;
                    if (v11s) {
                      const v8 /*: string */ = "on ";
                      const v9 /*: string */ = ("" + v8 + $.read(v7));
                      v11 = v9;
                    } else {
                      const v10 /*: string */ = "off";
                      v11 = v10;
                    }
                    return v11;
                  });
                  const v12 /*: () => DomText */ = $.lazy(() => {
                    const v12 /*: DomText */ = $.text($.read(v11));
                    $.effect(s, [v11], () => { v12.data = $.read(v11); });
                    return v12;
                  });
                  const v13 /*: Html */ = [v12];
                  return v13;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<boolean> */, v1 /*: Tracked<string> */) /*: Html */ {
                  const v2 /*: Html */ = f0($.createCallScope(s, 2), v0, v1);
                  return v2;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[boolean, string]> */) /*: Html */ => f1(s, $.constant(args[0]), $.constant(args[1])),
                };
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
                  let label = "item ".concat(name);
                  let title = "about ".concat(name);
                  <button class={class} disabled={disabled}><b>{title}</b>{label}</button>
                }

                page Test(enabled: Bool, name: String) {
                  state fn body() -> Html {
                    <Row enabled={enabled} name={name}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Row@f0(
                  enabled@v6: Bool,
                  name@v7: String,
                ) -> Html {
                  let v10: String = match v6 {
                    true => {
                      let v8: String = "danger"
                      v8
                    }
                    false => {
                      let v9: String = ""
                      v9
                    }
                  }
                  let v11: Bool = bool_not(v6)
                  let v12: String = "item "
                  let v13: String = string_concat(v12, v7)
                  let v14: String = "about "
                  let v15: String = string_concat(v14, v7)
                  let v16: Html = escape(v15)
                  let v17: Html = concat(v16)
                  let v18: Html = element("b", {}, v17)
                  let v19: Html = escape(v13)
                  let v20: Html = concat(v18, v19)
                  let v21: Html = element("button", {class: v10, disabled: v11}, v20)
                  v21
                }
                state fn body@f1(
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
                function f0(s /*: Scope */, v6 /*: Tracked<boolean> */, v7 /*: Tracked<string> */) /*: Html */ {
                  const v10 /*: () => string */ = () => {
                    const v10s /*: boolean */ = $.read(v6);
                    const v10 /*: string */ = (
                      v10s ? "danger" :
                      ""
                    );
                    return v10;
                  };
                  const v11 /*: () => boolean */ = () => (!$.read(v6));
                  const v12 /*: string */ = "item ";
                  const v13 /*: () => string */ = () => ("" + v12 + $.read(v7));
                  const v14 /*: string */ = "about ";
                  const v15 /*: () => string */ = () => ("" + v14 + $.read(v7));
                  const v21 /*: () => DomElement */ = $.lazy(() => {
                    const v21 /*: DomElement */ = t0();
                    const v18 = v21.firstChild;
                    ASSERT(v18 instanceof Element && v18.localName === "b", "a clone has the shape of its template");
                    const v19 = $.textAt(v21, v18.nextSibling);
                    ASSERT(v19 instanceof Text, "a clone has the shape of its template");
                    $.effect(s, [v6], (last /*: string | void */) => {
                      const next = v10();
                      if (next !== last) v21.setAttribute("class", next);
                      return next;
                    });
                    $.effect(s, [v6], (last /*: boolean | void */) => {
                      const next = v11();
                      if (next !== last) v21.toggleAttribute("disabled", next);
                      return next;
                    });
                    $.effect(s, [v7], (last /*: string | void */) => {
                      const next = v15();
                      if (next !== last) $.setText(v18, next);
                      return next;
                    });
                    $.effect(s, [v7], (last /*: string | void */) => {
                      const next = v13();
                      if (next !== last) v19.data = next;
                      return next;
                    });
                    return v21;
                  });
                  return v21;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<boolean> */, v1 /*: Tracked<string> */) /*: Html */ {
                  const v2 /*: Html */ = f0($.createCallScope(s, 2), v0, v1);
                  return v2;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[boolean, string]> */) /*: Html */ => f1(s, $.constant(args[0]), $.constant(args[1])),
                };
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
                  state fn body() -> Html {
                    <Count count={Some(state || 1)}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn Count@f0(
                  count@v5: Option[StateFn[Int]],
                ) -> Html {
                  let v9: Int = match v5 {
                    Some(v6: StateFn[Int]) => {
                      let v7: Int = v6()
                      v7
                    }
                    None => {
                      let v8: Int = 0
                      v8
                    }
                  }
                  let v10: String = int_to_string(v9)
                  let v11: Html = escape(v10)
                  let v12: Html = concat(v11)
                  v12
                }
                state fn body@f1() -> Html {
                  let v1: StateFn[Int] = l0[]
                  let v2: Option[StateFn[Int]] = Some(v1)
                  let v3: Html = f0(v2)
                  v3
                }
                state lambda l0[]() -> Int {
                  let v0: Int = 1
                  v0
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v5 /*: Tracked<Option<RenderFn<[], Tracked<number>>>> */) /*: Html */ {
                  const v9a0 = (v9scope /*: Scope */, [v6] /*: Readonly<[Tracked<RenderFn<[], Tracked<number>>>]> */) /*: Tracked<number> */ => {
                    const v7 /*: Tracked<number> */ = $.apply(v9scope, 7, v6);
                    return v7;
                  };
                  const v9a1 = (v9scope /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<number> */ => {
                    const v8 /*: number */ = 0;
                    return $.constant(v8);
                  };
                  const v9 /*: Tracked<number> */ = $.match(s, 9, [v5], () => {
                    const v9s /*: Option<RenderFn<[], Tracked<number>>> */ = $.read(v5);
                    return (
                      v9s._tag === "None" ? $.arm(1, v9a1, []) :
                      $.arm(0, v9a0, [v9s.value])
                    );
                  });
                  const v10 /*: Tracked<string> */ = $.memo(s, [v9], () => String($.read(v9)));
                  const v11 /*: () => DomText */ = $.lazy(() => {
                    const v11 /*: DomText */ = $.text($.read(v10));
                    $.effect(s, [v10], () => { v11.data = $.read(v10); });
                    return v11;
                  });
                  const v12 /*: Html */ = [v11];
                  return v12;
                }
                function f1(s /*: Scope */) /*: Html */ {
                  const v1 /*: RenderFn<[], Tracked<number>> */ = $.renderFn(0, l0, []);
                  const v2 /*: Option<RenderFn<[], Tracked<number>>> */ = ({_tag: "Some", value: v1});
                  const v3 /*: Html */ = f0($.createCallScope(s, 3), $.constant(v2));
                  return v3;
                }
                function l0(s /*: Scope */, [] /*: Readonly<[]> */) /*: Tracked<number> */ {
                  const v0 /*: number */ = 1;
                  return $.constant(v0);
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f1(s),
                };
            "#]],
        );
    }

    #[test]
    fn keyed_loop_whose_key_captures_a_tracked_value() {
        check(
            indoc! {r#"
                page Test(prefix: String, items: Array[String]) {
                  state fn body() -> Html {
                    <ul>
                      {for item in items key prefix.concat(item) {
                        <li>{item}</li>
                      }}
                    </ul>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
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
                  let v16: Html = slot(v10)
                  let v11: Html = concat(v16)
                  let v12: Html = element("ul", {}, v11)
                  v12
                }
                lambda l0[
                  v4: String,
                ](
                  v2: String,
                ) -> String {
                  let v3: String = string_concat(v4, v2)
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], [["["], ["]"]]]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<string> */, v1 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v5 /*: Tracked<Fn<[string], string>> */ = $.memo(s, [v0], () => ((v4 /*: string */) => (v2 /*: string */) /*: string */ => {
                    const v3 /*: string */ = ("" + v4 + v2);
                    return v3;
                  })($.read(v0)));
                  const v10 /*: Html */ = $.loopHtml(s, 10, v1, v5, (v10scope, v6) => {
                    const v9 /*: () => DomElement */ = $.lazy(() => {
                      const v9 /*: DomElement */ = t1();
                      $.effect(v10scope, [v6], () => { $.setText(v9, $.read(v6)); });
                      return v9;
                    });
                    return v9;
                  });
                  const v12 /*: () => DomElement */ = $.lazy(() => {
                    const v12 /*: DomElement */ = t0();
                    const v12n1 = v12.firstChild;
                    ASSERT(v12n1 instanceof Comment, "a clone has the shape of its template");
                    const v12n2 = $.closeOf(v12n1);
                    ASSERT(v12n2 instanceof Comment, "a clone has the shape of its template");
                    $.insert(v12, v12n1, v12n2, v10);
                    return v12;
                  });
                  return v12;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[string, ReadonlyArray<string>]> */) /*: Html */ => f0(s, $.constant(args[0]), $.constant(args[1])),
                };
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
                  state fn body() -> Html {
                    <Items ids={ids}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn Items@f0(
                  ids@v4: Array[Int],
                ) -> Html {
                  let v6: Fn[Int, Int] = l0[]
                  let v12: Html = for v7: Int in v4 key v6 {
                    let v8: String = int_to_string(v7)
                    let v9: Html = escape(v8)
                    let v10: Html = concat(v9)
                    let v11: Html = element("li", {}, v10)
                    v11
                  }
                  let v15: Html = slot(v12)
                  let v13: Html = concat(v15)
                  let v14: Html = element("ul", {}, v13)
                  v14
                }
                state fn body@f1(
                  ids@v0: Array[Int],
                ) -> Html {
                  let v1: Html = f0(v0)
                  v1
                }
                lambda l0[](
                  v5: Int,
                ) -> Int {
                  v5
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], [["["], ["]"]]]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v4 /*: Tracked<ReadonlyArray<number>> */) /*: Html */ {
                  const v6 /*: Fn<[number], number> */ = (v5 /*: number */) /*: number */ => {
                    return v5;
                  };
                  const v12 /*: Html */ = $.loopHtml(s, 12, v4, $.constant(v6), (v12scope, v7s) => {
                    const v7 /*: number */ = $.read(v7s);
                    const v8 /*: string */ = String(v7);
                    const v11 /*: () => DomElement */ = $.lazy(() => {
                      const v11 /*: DomElement */ = t1();
                      v11.textContent = v8;
                      return v11;
                    });
                    return v11;
                  });
                  const v14 /*: () => DomElement */ = $.lazy(() => {
                    const v14 /*: DomElement */ = t0();
                    const v14n1 = v14.firstChild;
                    ASSERT(v14n1 instanceof Comment, "a clone has the shape of its template");
                    const v14n2 = $.closeOf(v14n1);
                    ASSERT(v14n2 instanceof Comment, "a clone has the shape of its template");
                    $.insert(v14, v14n1, v14n2, v12);
                    return v14;
                  });
                  return v14;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<ReadonlyArray<number>> */) /*: Html */ {
                  const v1 /*: Html */ = f0($.createCallScope(s, 1), v0);
                  return v1;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[ReadonlyArray<number>]> */) /*: Html */ => f1(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn island_in_a_template_and_a_separator_outside_one() {
        check(
            indoc! {r#"
                state fn Counter(label: String) -> Html {
                  <b>{label}</b>
                }

                page Test {
                  state fn body() -> Html {
                    let a = "A";
                    let b = "B";
                    <>
                      <div><Counter label="C"/></div>
                      {a}{b}
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn Counter@f0(
                  label@v10: String,
                ) -> Html {
                  let v11: Html = escape(v10)
                  let v12: Html = concat(v11)
                  let v13: Html = element("b", {}, v12)
                  v13
                }
                state fn body@f1() -> Html {
                  let v0: String = "A"
                  let v1: String = "B"
                  let v2: String = "C"
                  let v3: Html = f0(v2)
                  let v14: Html = slot(v3)
                  let v4: Html = concat(v14)
                  let v5: Html = element("div", {}, v4)
                  let v6: Html = escape(v0)
                  let v7: Html = escape(v1)
                  let v15: Html = separator()
                  let v8: Html = concat(v5, v6, v15, v7)
                  v8
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["b", [], []]);
                const t1 /*: () => DomElement */ = $.template(["div", [], [["["], ["]"]]]);
                function f0(s /*: Scope */, v10 /*: Tracked<string> */) /*: Html */ {
                  const v13 /*: () => DomElement */ = $.lazy(() => {
                    const v13 /*: DomElement */ = t0();
                    $.effect(s, [v10], () => { $.setText(v13, $.read(v10)); });
                    return v13;
                  });
                  return v13;
                }
                function f1(s /*: Scope */) /*: Html */ {
                  const v0 /*: string */ = "A";
                  const v1 /*: string */ = "B";
                  const v2 /*: string */ = "C";
                  const v3 /*: Html */ = f0($.createCallScope(s, 3), $.constant(v2));
                  const v5 /*: () => DomElement */ = $.lazy(() => {
                    const v5 /*: DomElement */ = t1();
                    const v5n1 = v5.firstChild;
                    ASSERT(v5n1 instanceof Comment, "a clone has the shape of its template");
                    const v5n2 = $.closeOf(v5n1);
                    ASSERT(v5n2 instanceof Comment, "a clone has the shape of its template");
                    $.insert(v5, v5n1, v5n2, v3);
                    return v5;
                  });
                  const v6 /*: () => DomText */ = $.lazy(() => $.text(v0));
                  const v7 /*: () => DomText */ = $.lazy(() => $.text(v1));
                  const v15 /*: () => DomComment */ = $.lazy(() => $.comment(""));
                  const v8 /*: Html */ = [v5, v6, v15, v7];
                  return v8;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f1(s),
                };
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
                  state fn body() -> Html {
                    <Panel title={title} open={open} name={name} items={items}/>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn Panel@f0(
                  title@v10: String,
                  open@v11: Bool,
                  name@v12: String,
                  items@v13: Array[String],
                ) -> Html {
                  let v14: Html = text("Items")
                  let v15: Html = concat(v14)
                  let v16: Html = element("h1", {}, v15)
                  let v17: Int = 1
                  let v18: String = int_to_string(v17)
                  let v19: Html = escape(v18)
                  let v20: Html = text(" of ")
                  let v21: Html = escape(v12)
                  let v37: Html = separator()
                  let v38: Html = separator()
                  let v22: Html = concat(v19, v37, v20, v38, v21)
                  let v23: Html = element("p", {}, v22)
                  let v28: Html = for v24: String in v13 {
                    let v25: Html = escape(v24)
                    let v26: Html = concat(v25)
                    let v27: Html = element("li", {}, v26)
                    v27
                  }
                  let v31: MutFn[PointerEvent, Tuple[]] = l0[]
                  let v32: Html = text("go")
                  let v33: Html = concat(v32)
                  let v34: Html = element("button", {}, v33) on_click v31
                  let v39: Html = slot(v28)
                  let v35: Html = concat(v16, v23, v39, v34)
                  let v36: Html = element("details", {title: v10, open: v11}, v35)
                  v36
                }
                state fn body@f1(
                  title@v0: String,
                  open@v1: Bool,
                  name@v2: String,
                  items@v3: Array[String],
                ) -> Html {
                  let v4: Html = f0(v0, v1, v2, v3)
                  v4
                }
                mut lambda l0[](
                  v29: PointerEvent,
                ) -> Tuple[] {
                  let v30: Tuple[] = ()
                  v30
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["details", [], [["h1", [], ["Items"]], ["p", [], ["", [""], " of ", [""], ""]], ["["], ["]"], ["button", [], ["go"]]]]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v10 /*: Tracked<string> */, v11 /*: Tracked<boolean> */, v12 /*: Tracked<string> */, v13 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v17 /*: number */ = 1;
                  const v18 /*: string */ = String(v17);
                  const v28 /*: Html */ = $.loopHtml(s, 28, v13, null, (v28scope, v24) => {
                    const v27 /*: () => DomElement */ = $.lazy(() => {
                      const v27 /*: DomElement */ = t1();
                      $.effect(v28scope, [v24], () => { $.setText(v27, $.read(v24)); });
                      return v27;
                    });
                    return v27;
                  });
                  const v31 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = (v29 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v30 /*: Readonly<[]> */ = [];
                    return v30;
                  };
                  const v36 /*: () => DomElement */ = $.lazy(() => {
                    const v36 /*: DomElement */ = t0();
                    const v16 = v36.firstChild;
                    ASSERT(v16 instanceof Element && v16.localName === "h1", "a clone has the shape of its template");
                    const v23 = v16.nextSibling;
                    ASSERT(v23 instanceof Element && v23.localName === "p", "a clone has the shape of its template");
                    const v19 = $.textAt(v23, v23.firstChild);
                    ASSERT(v19 instanceof Text, "a clone has the shape of its template");
                    const v37 = v19.nextSibling;
                    ASSERT(v37 instanceof Comment, "a clone has the shape of its template");
                    const v20 = $.textAt(v23, v37.nextSibling);
                    ASSERT(v20 instanceof Text, "a clone has the shape of its template");
                    const v38 = v20.nextSibling;
                    ASSERT(v38 instanceof Comment, "a clone has the shape of its template");
                    const v21 = $.textAt(v23, v38.nextSibling);
                    ASSERT(v21 instanceof Text, "a clone has the shape of its template");
                    const v36n9 = v23.nextSibling;
                    ASSERT(v36n9 instanceof Comment, "a clone has the shape of its template");
                    const v36n10 = $.closeOf(v36n9);
                    ASSERT(v36n10 instanceof Comment, "a clone has the shape of its template");
                    const v34 = v36n10.nextSibling;
                    ASSERT(v34 instanceof Element && v34.localName === "button", "a clone has the shape of its template");
                    $.effect(s, [v10], () => { v36.setAttribute("title", $.read(v10)); });
                    $.effect(s, [v11], () => { v36.toggleAttribute("open", $.read(v11)); });
                    v19.data = v18;
                    $.effect(s, [v12], () => { v21.data = $.read(v12); });
                    $.insert(v36, v36n9, v36n10, v28);
                    $.onClick(v34, v31);
                    return v36;
                  });
                  return v36;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<string> */, v1 /*: Tracked<boolean> */, v2 /*: Tracked<string> */, v3 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v4 /*: Html */ = f0($.createCallScope(s, 4), v0, v1, v2, v3);
                  return v4;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[string, boolean, string, ReadonlyArray<string>]> */) /*: Html */ => f1(s, $.constant(args[0]), $.constant(args[1]), $.constant(args[2]), $.constant(args[3])),
                };
            "#]],
        );
    }

    #[test]
    fn filter_in_render_code_recomputes_on_what_its_body_reads() {
        check(
            indoc! {r#"
                page Test(items: Array[Int]) {
                  state fn body() -> Html {
                    let (min, _) = create_state(1);
                    <>{items.filter(|n| min < n).len().to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
                  items@v0: Array[Int],
                ) -> Html {
                  let v1: Int = 1
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v1)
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
                function f0(s /*: Scope */, v0 /*: Tracked<ReadonlyArray<number>> */) /*: Html */ {
                  const v1 /*: number */ = 1;
                  const v2 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 2, v1);
                  const v3 /*: Tracked<number> */ = $.memo(s, [v2], () => $.read(v2)[0]);
                  const v6 /*: Tracked<ReadonlyArray<number>> */ = $.memo(s, [v0, v3], () => $.read(v0).filter((v4 /*: number */) /*: boolean */ => {
                    const v5 /*: boolean */ = ($.read(v3) < v4);
                    return v5;
                  }));
                  const v7 /*: Tracked<number> */ = $.memo(s, [v6], () => $.read(v6).length);
                  const v8 /*: Tracked<string> */ = $.memo(s, [v7], () => String($.read(v7)));
                  const v9 /*: () => DomText */ = $.lazy(() => {
                    const v9 /*: DomText */ = $.text($.read(v8));
                    $.effect(s, [v8], () => { v9.data = $.read(v8); });
                    return v9;
                  });
                  const v10 /*: Html */ = [v9];
                  return v10;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[ReadonlyArray<number>]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn loop_over_array() {
        check(
            indoc! {r#"
                page Test(items: Array[String]) {
                  state fn body() -> Html {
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
                state fn body@f0(
                  items@v0: Array[String],
                ) -> Html {
                  let v5: Html = for v1: String in v0 {
                    let v2: Html = escape(v1)
                    let v3: Html = concat(v2)
                    let v4: Html = element("li", {}, v3)
                    v4
                  }
                  let v10: Html = slot(v5)
                  let v6: Html = concat(v10)
                  let v7: Html = element("ul", {}, v6)
                  v7
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["ul", [], [["["], ["]"]]]);
                const t1 /*: () => DomElement */ = $.template(["li", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v5 /*: Html */ = $.loopHtml(s, 5, v0, null, (v5scope, v1) => {
                    const v4 /*: () => DomElement */ = $.lazy(() => {
                      const v4 /*: DomElement */ = t1();
                      $.effect(v5scope, [v1], () => { $.setText(v4, $.read(v1)); });
                      return v4;
                    });
                    return v4;
                  });
                  const v7 /*: () => DomElement */ = $.lazy(() => {
                    const v7 /*: DomElement */ = t0();
                    const v7n1 = v7.firstChild;
                    ASSERT(v7n1 instanceof Comment, "a clone has the shape of its template");
                    const v7n2 = $.closeOf(v7n1);
                    ASSERT(v7n2 instanceof Comment, "a clone has the shape of its template");
                    $.insert(v7, v7n1, v7n2, v5);
                    return v7;
                  });
                  return v7;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[ReadonlyArray<string>]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn counter() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let counter = create_state(0);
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
                state fn body@f0() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v11: MutFn[PointerEvent, Tuple[]] = l1[v1]
                  let v12: String = int_to_string(v2)
                  let v13: Html = escape(v12)
                  let v14: Html = concat(v13)
                  let v15: Html = element("button", {}, v14) on_click v11
                  v15
                }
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
                  v3: PointerEvent,
                ) -> Tuple[] {
                  let v4: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v10, 1)
                  let v8: Fn[Int, Int] = l0[]
                  let v9: Tuple[] = v4(v8)
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                function f0(s /*: Scope */) /*: Html */ {
                  const v0 /*: number */ = 0;
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 1, v0);
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v11 /*: Tracked<Fn<[T_PointerEvent], Readonly<[]>>> */ = $.memo(s, [v1], () => ((v10 /*: Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]> */) => (v3 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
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
                  const v15 /*: () => DomElement */ = $.lazy(() => {
                    const v15 /*: DomElement */ = t0();
                    $.onClick(v15, v11);
                    $.effect(s, [v2], (last /*: string | void */) => {
                      const next = v12();
                      if (next !== last) $.setText(v15, next);
                      return next;
                    });
                    return v15;
                  });
                  return v15;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn counter_whose_handler_captures_the_setter() {
        check(
            indoc! {r#"
                page Test() {
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
                    <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v1, 1)
                  let v11: MutFn[PointerEvent, Tuple[]] = l1[v3]
                  let v12: String = int_to_string(v2)
                  let v13: Html = escape(v12)
                  let v14: Html = concat(v13)
                  let v15: Html = element("button", {}, v14) on_click v11
                  v15
                }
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
                  v4: PointerEvent,
                ) -> Tuple[] {
                  let v8: Fn[Int, Int] = l0[]
                  let v9: Tuple[] = v10(v8)
                  v9
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], []]);
                function f0(s /*: Scope */) /*: Html */ {
                  const v0 /*: number */ = 0;
                  const v1 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 1, v0);
                  const v2 /*: Tracked<number> */ = $.memo(s, [v1], () => $.read(v1)[0]);
                  const v3 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v1)[1];
                  const v11 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = ((v10 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v4 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v8 /*: Fn<[number], number> */ = (v5 /*: number */) /*: number */ => {
                      const v6 /*: number */ = 1;
                      const v7 /*: number */ = ((v5 + v6) | 0);
                      return v7;
                    };
                    const v9 /*: Readonly<[]> */ = v10(v8);
                    return v9;
                  })(v3);
                  const v12 /*: () => string */ = () => String($.read(v2));
                  const v15 /*: () => DomElement */ = $.lazy(() => {
                    const v15 /*: DomElement */ = t0();
                    $.onClick(v15, v11);
                    $.effect(s, [v2], (last /*: string | void */) => {
                      const next = v12();
                      if (next !== last) $.setText(v15, next);
                      return next;
                    });
                    return v15;
                  });
                  return v15;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[]> */) /*: Html */ => f0(s),
                };
            "#]],
        );
    }

    #[test]
    fn render_lambda_with_a_capture() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  state fn body() -> Html {
                    let greet = || <b>{name}</b>;
                    <>{greet()}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
                  name@v0: String,
                ) -> Html {
                  let v5: Fn[Html] = l0[v0]
                  let v6: Html = v5()
                  let v10: Html = slot(v6)
                  let v7: Html = concat(v10)
                  v7
                }
                lambda l0[
                  v4: String,
                ]() -> Html {
                  let v1: Html = escape(v4)
                  let v2: Html = concat(v1)
                  let v3: Html = element("b", {}, v2)
                  v3
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                const t0 /*: () => DomElement */ = $.template(["b", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<string> */) /*: Html */ {
                  const v5 /*: Tracked<RenderFn<[], Html>> */ = $.memo(s, [v0], () => $.renderFn(0, l0, [$.read(v0)]));
                  const v6 /*: Html */ = $.applyHtml(s, 6, v5);
                  const v10 /*: Html */ = $.slot(v6);
                  const v7 /*: Html */ = [v10];
                  return v7;
                }
                function l0(s /*: Scope */, [v4] /*: Readonly<[Tracked<string>]> */) /*: Html */ {
                  const v3 /*: () => DomElement */ = $.lazy(() => {
                    const v3 /*: DomElement */ = t0();
                    $.effect(s, [v4], () => { $.setText(v3, $.read(v4)); });
                    return v3;
                  });
                  return v3;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[string]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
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
                  state fn body() -> Html {
                    <>{choose(enabled, <>yes</>, <>no</>)}</>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                fn choose@f0(
                  enabled@v9: Bool,
                  yes@v10: Html,
                  no@v11: Html,
                ) -> Html {
                  let v12: Html = match v9 {
                    true => {
                      let v13: Html = slot(v10)
                      v13
                    }
                    false => {
                      let v14: Html = slot(v11)
                      v14
                    }
                  }
                  v12
                }
                state fn body@f1(
                  enabled@v0: Bool,
                ) -> Html {
                  let v1: Html = text("yes")
                  let v2: Html = concat(v1)
                  let v3: Html = text("no")
                  let v4: Html = concat(v3)
                  let v5: Html = f0(v0, v2, v4)
                  let v15: Html = slot(v5)
                  let v6: Html = concat(v15)
                  v6
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                function f0(s /*: Scope */, v9 /*: Tracked<boolean> */, v10 /*: Html */, v11 /*: Html */) /*: Html */ {
                  const v12a0 = (v12scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v13 /*: Html */ = $.slot(v10);
                    return v13;
                  };
                  const v12a1 = (v12scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v14 /*: Html */ = $.slot(v11);
                    return v14;
                  };
                  const v12 /*: Html */ = $.matchHtml(s, 12, [v9], () => {
                    const v12s /*: boolean */ = $.read(v9);
                    return (
                      v12s ? $.arm(0, v12a0, []) :
                      $.arm(1, v12a1, [])
                    );
                  });
                  return v12;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<boolean> */) /*: Html */ {
                  const v1 /*: () => DomText */ = $.lazy(() => $.text("yes"));
                  const v2 /*: Html */ = [v1];
                  const v3 /*: () => DomText */ = $.lazy(() => $.text("no"));
                  const v4 /*: Html */ = [v3];
                  const v5 /*: Html */ = f0($.createCallScope(s, 5), v0, v2, v4);
                  const v15 /*: Html */ = $.slot(v5);
                  const v6 /*: Html */ = [v15];
                  return v6;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[boolean]> */) /*: Html */ => f1(s, $.constant(args[0])),
                };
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
                  state fn body() -> Html {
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
                state fn body@f1(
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
                      let v22: Int = match v0 {
                        Item::A {value: true} => {
                          let v18: Int = 1
                          v18
                        }
                        Item::A {value: false} => {
                          let v19: Int = 0
                          v19
                        }
                        Item::B {value: Some(v20: Int)} => {
                          v20
                        }
                        Item::B {value: None} => {
                          let v21: Int = 0
                          v21
                        }
                      }
                      let v6: String = int_to_string(v22)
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
                function f1(s /*: Scope */, v0 /*: Tracked<T_Item> */) /*: Html */ {
                  const v9a0 = (v9scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v1 /*: () => DomText */ = $.lazy(() => $.text("A"));
                    const v2 /*: Html */ = [v1];
                    return v2;
                  };
                  const v9a1 = (v9scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v3 /*: () => DomText */ = $.lazy(() => $.text("B"));
                    const v4 /*: Html */ = [v3];
                    return v4;
                  };
                  const v9a2 = (v9scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v22 /*: Tracked<number> */ = $.memo(v9scope, [v0], () => {
                      const v22s /*: T_Item */ = $.read(v0);
                      const v22 /*: number */ = (
                        v22s._tag === "A" ? (
                          v22s["value"] ? 1 :
                          0
                        ) :
                        v22s["value"]._tag === "None" ? 0 :
                        v22s["value"].value
                      );
                      return v22;
                    });
                    const v6 /*: Tracked<string> */ = $.memo(v9scope, [v22], () => String($.read(v22)));
                    const v7 /*: () => DomText */ = $.lazy(() => {
                      const v7 /*: DomText */ = $.text($.read(v6));
                      $.effect(v9scope, [v6], () => { v7.data = $.read(v6); });
                      return v7;
                    });
                    const v8 /*: Html */ = [v7];
                    return v8;
                  };
                  const v9 /*: Html */ = $.matchHtml(s, 9, [v0], () => {
                    const v9s /*: T_Item */ = $.read(v0);
                    return (
                      v9s._tag === "A" ? (
                        v9s["value"] ? $.arm(0, v9a0, []) :
                        $.arm(2, v9a2, [])
                      ) :
                      v9s["value"]._tag === "None" ? $.arm(2, v9a2, []) :
                      $.arm(1, v9a1, [])
                    );
                  });
                  return v9;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[T_Item]> */) /*: Html */ => f1(s, $.constant(args[0])),
                };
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
                  state fn body() -> Html {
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
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<T_Item> */) /*: Html */ {
                  const v9a0 = (v9scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v1 /*: () => DomText */ = $.lazy(() => $.text("A"));
                    const v2 /*: Html */ = [v1];
                    return v2;
                  };
                  const v9a1 = (v9scope /*: Scope */, [v3] /*: Readonly<[Tracked<number>]> */) /*: Html */ => {
                    const v4 /*: Tracked<string> */ = $.memo(v9scope, [v3], () => String($.read(v3)));
                    const v5 /*: () => DomText */ = $.lazy(() => {
                      const v5 /*: DomText */ = $.text($.read(v4));
                      $.effect(v9scope, [v4], () => { v5.data = $.read(v4); });
                      return v5;
                    });
                    const v6 /*: Html */ = [v5];
                    return v6;
                  };
                  const v9a2 = (v9scope /*: Scope */, [] /*: Readonly<[]> */) /*: Html */ => {
                    const v7 /*: () => DomText */ = $.lazy(() => $.text("other"));
                    const v8 /*: Html */ = [v7];
                    return v8;
                  };
                  const v9 /*: Html */ = $.matchHtml(s, 9, [v0], () => {
                    const v9s /*: T_Item */ = $.read(v0);
                    return (
                      v9s._tag === "A" ? (
                        v9s["value"] ? $.arm(0, v9a0, []) :
                        $.arm(2, v9a2, [])
                      ) :
                      v9s["value"]._tag === "None" ? $.arm(2, v9a2, []) :
                      $.arm(1, v9a1, [v9s["value"].value])
                    );
                  });
                  return v9;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[T_Item]> */) /*: Html */ => f0(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn is_some_and_is_none_of_static_options() {
        check(
            indoc! {r#"
                page Test(a: Option[Int], b: Option[String], c: Option[Int]) {
                  state fn body() -> Html {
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
                state fn body@f3(
                  a@v0: Option[Int],
                  b@v1: Option[String],
                  c@v2: Option[Int],
                ) -> Html {
                  let v28: Bool = match v0 {
                    Some(_) => {
                      let v26: Bool = false
                      v26
                    }
                    None => {
                      let v27: Bool = true
                      v27
                    }
                  }
                  let v4: Html = element("input", {disabled: v28})
                  let v31: Bool = match v1 {
                    Some(_) => {
                      let v29: Bool = false
                      v29
                    }
                    None => {
                      let v30: Bool = true
                      v30
                    }
                  }
                  let v6: Html = element("input", {disabled: v31})
                  let v34: Bool = match v2 {
                    Some(_) => {
                      let v32: Bool = true
                      v32
                    }
                    None => {
                      let v33: Bool = false
                      v33
                    }
                  }
                  let v8: Html = element("input", {disabled: v34})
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
                function f3(s /*: Scope */, v0 /*: Tracked<Option<number>> */, v1 /*: Tracked<Option<string>> */, v2 /*: Tracked<Option<number>> */) /*: Html */ {
                  const v28 /*: () => boolean */ = () => {
                    const v28s /*: Option<number> */ = $.read(v0);
                    const v28 /*: boolean */ = v28s._tag === "None";
                    return v28;
                  };
                  const v4 /*: () => DomElement */ = $.lazy(() => {
                    const v4 /*: DomElement */ = t0();
                    $.effect(s, [v0], (last /*: boolean | void */) => {
                      const next = v28();
                      if (next !== last) v4.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v4;
                  });
                  const v31 /*: () => boolean */ = () => {
                    const v31s /*: Option<string> */ = $.read(v1);
                    const v31 /*: boolean */ = v31s._tag === "None";
                    return v31;
                  };
                  const v6 /*: () => DomElement */ = $.lazy(() => {
                    const v6 /*: DomElement */ = t1();
                    $.effect(s, [v1], (last /*: boolean | void */) => {
                      const next = v31();
                      if (next !== last) v6.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v6;
                  });
                  const v34 /*: () => boolean */ = () => {
                    const v34s /*: Option<number> */ = $.read(v2);
                    const v34 /*: boolean */ = v34s._tag === "Some";
                    return v34;
                  };
                  const v8 /*: () => DomElement */ = $.lazy(() => {
                    const v8 /*: DomElement */ = t2();
                    $.effect(s, [v2], (last /*: boolean | void */) => {
                      const next = v34();
                      if (next !== last) v8.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v8;
                  });
                  const v9 /*: Html */ = [v4, v6, v8];
                  return v9;
                }
                export const islands = {
                  "3": (s /*: Scope */, args /*: Readonly<[Option<number>, Option<string>, Option<number>]> */) /*: Html */ => f3(s, $.constant(args[0]), $.constant(args[1]), $.constant(args[2])),
                };
            "#]],
        );
    }

    #[test]
    fn is_empty_of_static_arrays() {
        check(
            indoc! {r#"
                page Test(a: Array[String], b: Array[Int]) {
                  state fn body() -> Html {
                    <>
                      <input disabled={a.is_empty()}/>
                      <input disabled={b.is_empty()}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f0(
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
                function f0(s /*: Scope */, v0 /*: Tracked<ReadonlyArray<string>> */, v1 /*: Tracked<ReadonlyArray<number>> */) /*: Html */ {
                  const v2 /*: () => boolean */ = () => ($.read(v0).length === 0);
                  const v3 /*: () => DomElement */ = $.lazy(() => {
                    const v3 /*: DomElement */ = t0();
                    $.effect(s, [v0], (last /*: boolean | void */) => {
                      const next = v2();
                      if (next !== last) v3.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v3;
                  });
                  const v4 /*: () => boolean */ = () => ($.read(v1).length === 0);
                  const v5 /*: () => DomElement */ = $.lazy(() => {
                    const v5 /*: DomElement */ = t1();
                    $.effect(s, [v1], (last /*: boolean | void */) => {
                      const next = v4();
                      if (next !== last) v5.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v5;
                  });
                  const v6 /*: Html */ = [v3, v5];
                  return v6;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[ReadonlyArray<string>, ReadonlyArray<number>]> */) /*: Html */ => f0(s, $.constant(args[0]), $.constant(args[1])),
                };
            "#]],
        );
    }

    #[test]
    fn unwrap_or_of_static_options() {
        check(
            indoc! {r#"
                page Test(a: Option[String], b: Option[Int], n: Int) {
                  state fn body() -> Html {
                    <>
                      <p>{a.unwrap_or("none")}</p>
                      <p>{a.unwrap_or("item ".concat(n.to_string()))}</p>
                      <p>{b.unwrap_or(n * 2).to_string()}</p>
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- flat --
                state fn body@f2(
                  a@v0: Option[String],
                  b@v1: Option[Int],
                  n@v2: Int,
                ) -> Html {
                  let v3: String = "none"
                  let v36: String = match v0 {
                    Some(v35: String) => {
                      v35
                    }
                    None => {
                      v3
                    }
                  }
                  let v5: Html = escape(v36)
                  let v6: Html = concat(v5)
                  let v7: Html = element("p", {}, v6)
                  let v8: String = "item "
                  let v9: String = int_to_string(v2)
                  let v10: String = string_concat(v8, v9)
                  let v38: String = match v0 {
                    Some(v37: String) => {
                      v37
                    }
                    None => {
                      v10
                    }
                  }
                  let v12: Html = escape(v38)
                  let v13: Html = concat(v12)
                  let v14: Html = element("p", {}, v13)
                  let v15: Int = 2
                  let v16: Int = int_mul(v2, v15)
                  let v40: Int = match v1 {
                    Some(v39: Int) => {
                      v39
                    }
                    None => {
                      v16
                    }
                  }
                  let v18: String = int_to_string(v40)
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
                function f2(s /*: Scope */, v0 /*: Tracked<Option<string>> */, v1 /*: Tracked<Option<number>> */, v2 /*: Tracked<number> */) /*: Html */ {
                  const v3 /*: string */ = "none";
                  const v36 /*: () => string */ = () => {
                    const v36s /*: Option<string> */ = $.read(v0);
                    const v36 /*: string */ = (
                      v36s._tag === "None" ? v3 :
                      v36s.value
                    );
                    return v36;
                  };
                  const v7 /*: () => DomElement */ = $.lazy(() => {
                    const v7 /*: DomElement */ = t0();
                    $.effect(s, [v0], (last /*: string | void */) => {
                      const next = v36();
                      if (next !== last) $.setText(v7, next);
                      return next;
                    });
                    return v7;
                  });
                  const v8 /*: string */ = "item ";
                  const v9 /*: Tracked<string> */ = $.memo(s, [v2], () => String($.read(v2)));
                  const v10 /*: Tracked<string> */ = $.memo(s, [v9], () => ("" + v8 + $.read(v9)));
                  const v38 /*: () => string */ = () => {
                    const v38s /*: Option<string> */ = $.read(v0);
                    const v38 /*: string */ = (
                      v38s._tag === "None" ? $.read(v10) :
                      v38s.value
                    );
                    return v38;
                  };
                  const v14 /*: () => DomElement */ = $.lazy(() => {
                    const v14 /*: DomElement */ = t1();
                    $.effect(s, [v0, v10], (last /*: string | void */) => {
                      const next = v38();
                      if (next !== last) $.setText(v14, next);
                      return next;
                    });
                    return v14;
                  });
                  const v15 /*: number */ = 2;
                  const v16 /*: Tracked<number> */ = $.memo(s, [v2], () => Math.imul($.read(v2), v15));
                  const v40 /*: Tracked<number> */ = $.memo(s, [v1, v16], () => {
                    const v40s /*: Option<number> */ = $.read(v1);
                    const v40 /*: number */ = (
                      v40s._tag === "None" ? $.read(v16) :
                      v40s.value
                    );
                    return v40;
                  });
                  const v18 /*: () => string */ = () => String($.read(v40));
                  const v21 /*: () => DomElement */ = $.lazy(() => {
                    const v21 /*: DomElement */ = t2();
                    $.effect(s, [v40], (last /*: string | void */) => {
                      const next = v18();
                      if (next !== last) $.setText(v21, next);
                      return next;
                    });
                    return v21;
                  });
                  const v22 /*: Html */ = [v7, v14, v21];
                  return v22;
                }
                export const islands = {
                  "2": (s /*: Scope */, args /*: Readonly<[Option<string>, Option<number>, number]> */) /*: Html */ => f2(s, $.constant(args[0]), $.constant(args[1]), $.constant(args[2])),
                };
            "#]],
        );
    }

    #[test]
    fn prelude_methods_of_tracked_values() {
        check(
            indoc! {r#"
                page Test(items: Array[String]) {
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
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
                state fn body@f3(
                  items@v0: Array[String],
                ) -> Html {
                  let v1: Int = 0
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v1)
                  let v3: Int = tuple_index(v2, 0)
                  let v4: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v2, 1)
                  let v5: Option[String] = array_get(v0, v3)
                  let v13: MutFn[PointerEvent, Tuple[]] = l1[v4]
                  let v14: Html = text("next")
                  let v15: Html = concat(v14)
                  let v16: Html = element("button", {}, v15) on_click v13
                  let v17: Int = 3
                  let v18: Array[String] = array_slice(v0, v3, v17)
                  let v19: Bool = array_is_empty(v18)
                  let v20: Html = element("input", {disabled: v19})
                  let v47: Bool = match v5 {
                    Some(_) => {
                      let v45: Bool = true
                      v45
                    }
                    None => {
                      let v46: Bool = false
                      v46
                    }
                  }
                  let v22: Html = element("input", {disabled: v47})
                  let v50: Bool = match v5 {
                    Some(_) => {
                      let v48: Bool = false
                      v48
                    }
                    None => {
                      let v49: Bool = true
                      v49
                    }
                  }
                  let v24: Html = element("input", {disabled: v50})
                  let v25: String = "none"
                  let v52: String = match v5 {
                    Some(v51: String) => {
                      v51
                    }
                    None => {
                      v25
                    }
                  }
                  let v27: Html = escape(v52)
                  let v28: Html = concat(v27)
                  let v29: Html = element("p", {}, v28)
                  let v30: Html = concat(v16, v20, v22, v24, v29)
                  v30
                }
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
                  v6: PointerEvent,
                ) -> Tuple[] {
                  let v10: Fn[Int, Int] = l0[]
                  let v11: Tuple[] = v12(v10)
                  v11
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], ["next"]]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                const t3 /*: () => DomElement */ = $.template(["input", [], []]);
                const t4 /*: () => DomElement */ = $.template(["p", [], []]);
                function f3(s /*: Scope */, v0 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v1 /*: number */ = 0;
                  const v2 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 2, v1);
                  const v3 /*: Tracked<number> */ = $.memo(s, [v2], () => $.read(v2)[0]);
                  const v4 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v2)[1];
                  const v5 /*: Tracked<Option<string>> */ = $.memo(s, [v0, v3], () => $.arrayGet($.read(v0), $.read(v3)));
                  const v13 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = ((v12 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v6 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v10 /*: Fn<[number], number> */ = (v7 /*: number */) /*: number */ => {
                      const v8 /*: number */ = 1;
                      const v9 /*: number */ = ((v7 + v8) | 0);
                      return v9;
                    };
                    const v11 /*: Readonly<[]> */ = v12(v10);
                    return v11;
                  })(v4);
                  const v16 /*: () => DomElement */ = $.lazy(() => {
                    const v16 /*: DomElement */ = t0();
                    $.onClick(v16, v13);
                    return v16;
                  });
                  const v17 /*: number */ = 3;
                  const v18 /*: Tracked<ReadonlyArray<string>> */ = $.memo(s, [v0, v3], () => $.read(v0).slice(Math.max($.read(v3), 0), Math.max(v17, 0)));
                  const v19 /*: () => boolean */ = () => ($.read(v18).length === 0);
                  const v20 /*: () => DomElement */ = $.lazy(() => {
                    const v20 /*: DomElement */ = t1();
                    $.effect(s, [v18], (last /*: boolean | void */) => {
                      const next = v19();
                      if (next !== last) v20.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v20;
                  });
                  const v47 /*: () => boolean */ = () => {
                    const v47s /*: Option<string> */ = $.read(v5);
                    const v47 /*: boolean */ = v47s._tag === "Some";
                    return v47;
                  };
                  const v22 /*: () => DomElement */ = $.lazy(() => {
                    const v22 /*: DomElement */ = t2();
                    $.effect(s, [v5], (last /*: boolean | void */) => {
                      const next = v47();
                      if (next !== last) v22.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v22;
                  });
                  const v50 /*: () => boolean */ = () => {
                    const v50s /*: Option<string> */ = $.read(v5);
                    const v50 /*: boolean */ = v50s._tag === "None";
                    return v50;
                  };
                  const v24 /*: () => DomElement */ = $.lazy(() => {
                    const v24 /*: DomElement */ = t3();
                    $.effect(s, [v5], (last /*: boolean | void */) => {
                      const next = v50();
                      if (next !== last) v24.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v24;
                  });
                  const v25 /*: string */ = "none";
                  const v52 /*: () => string */ = () => {
                    const v52s /*: Option<string> */ = $.read(v5);
                    const v52 /*: string */ = (
                      v52s._tag === "None" ? v25 :
                      v52s.value
                    );
                    return v52;
                  };
                  const v29 /*: () => DomElement */ = $.lazy(() => {
                    const v29 /*: DomElement */ = t4();
                    $.effect(s, [v5], (last /*: string | void */) => {
                      const next = v52();
                      if (next !== last) $.setText(v29, next);
                      return next;
                    });
                    return v29;
                  });
                  const v30 /*: Html */ = [v16, v20, v22, v24, v29];
                  return v30;
                }
                export const islands = {
                  "3": (s /*: Scope */, args /*: Readonly<[ReadonlyArray<string>]> */) /*: Html */ => f3(s, $.constant(args[0])),
                };
            "#]],
        );
    }

    #[test]
    fn match_with_literal_arms_in_render_code() {
        check(
            indoc! {r#"
                page Test(a: Option[String], items: Array[String]) {
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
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
                state fn body@f0(
                  a@v0: Option[String],
                  items@v1: Array[String],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v2)
                  let v4: Int = tuple_index(v3, 0)
                  let v5: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v3, 1)
                  let v6: Option[String] = array_get(v1, v4)
                  let v14: MutFn[PointerEvent, Tuple[]] = l1[v5]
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
                  v7: PointerEvent,
                ) -> Tuple[] {
                  let v11: Fn[Int, Int] = l0[]
                  let v12: Tuple[] = v13(v11)
                  v12
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], ["next"]]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                function f0(s /*: Scope */, v0 /*: Tracked<Option<string>> */, v1 /*: Tracked<ReadonlyArray<string>> */) /*: Html */ {
                  const v2 /*: number */ = 0;
                  const v3 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 3, v2);
                  const v4 /*: Tracked<number> */ = $.memo(s, [v3], () => $.read(v3)[0]);
                  const v5 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v3)[1];
                  const v6 /*: Tracked<Option<string>> */ = $.memo(s, [v1, v4], () => $.arrayGet($.read(v1), $.read(v4)));
                  const v14 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = ((v13 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v7 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v11 /*: Fn<[number], number> */ = (v8 /*: number */) /*: number */ => {
                      const v9 /*: number */ = 1;
                      const v10 /*: number */ = ((v8 + v9) | 0);
                      return v10;
                    };
                    const v12 /*: Readonly<[]> */ = v13(v11);
                    return v12;
                  })(v5);
                  const v17 /*: () => DomElement */ = $.lazy(() => {
                    const v17 /*: DomElement */ = t0();
                    $.onClick(v17, v14);
                    return v17;
                  });
                  const v20 /*: () => boolean */ = () => {
                    const v20s /*: Option<string> */ = $.read(v0);
                    const v20 /*: boolean */ = v20s._tag === "None";
                    return v20;
                  };
                  const v21 /*: () => DomElement */ = $.lazy(() => {
                    const v21 /*: DomElement */ = t1();
                    $.effect(s, [v0], (last /*: boolean | void */) => {
                      const next = v20();
                      if (next !== last) v21.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v21;
                  });
                  const v24 /*: () => boolean */ = () => {
                    const v24s /*: Option<string> */ = $.read(v6);
                    const v24 /*: boolean */ = v24s._tag === "None";
                    return v24;
                  };
                  const v25 /*: () => DomElement */ = $.lazy(() => {
                    const v25 /*: DomElement */ = t2();
                    $.effect(s, [v6], (last /*: boolean | void */) => {
                      const next = v24();
                      if (next !== last) v25.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v25;
                  });
                  const v26 /*: Html */ = [v17, v21, v25];
                  return v26;
                }
                export const islands = {
                  "0": (s /*: Scope */, args /*: Readonly<[Option<string>, ReadonlyArray<string>]> */) /*: Html */ => f0(s, $.constant(args[0]), $.constant(args[1])),
                };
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
                    let (count, set_count) = create_state(0);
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
                  n@v23: Int,
                ) -> Bool {
                  let v24: Int = 2
                  let v25: Int = int_rem(v23, v24)
                  let v26: Int = 0
                  let v27: Bool = int_eq(v25, v26)
                  v27
                }
                state fn body@f1(
                  a@v0: Int,
                ) -> Html {
                  let v1: Int = 0
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v1)
                  let v3: Int = tuple_index(v2, 0)
                  let v4: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v2, 1)
                  let v12: MutFn[PointerEvent, Tuple[]] = l1[v4]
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
                  v5: PointerEvent,
                ) -> Tuple[] {
                  let v9: Fn[Int, Int] = l0[]
                  let v10: Tuple[] = v11(v9)
                  v10
                }

                -- js --
                // @flow strict
                import * as $ from "./runtime.js";
                import { ASSERT } from "./probes.js";
                /*:: import type { DomComment, DomElement, DomText, Fn, Html, Option, RenderFn, Scope, Tracked } from "./runtime.js"; */
                /*:: declare var Element: typeof DomElement; declare var Text: typeof DomText; declare var Comment: typeof DomComment; */
                /*:: type T_PointerEvent = { readonly "shift_key": boolean, readonly "ctrl_key": boolean, readonly "alt_key": boolean, readonly "meta_key": boolean, readonly "prevent_default": Fn<[], Readonly<[]>>, readonly "stop_propagation": Fn<[], Readonly<[]>> }; */
                const t0 /*: () => DomElement */ = $.template(["button", [], ["next"]]);
                const t1 /*: () => DomElement */ = $.template(["input", [], []]);
                const t2 /*: () => DomElement */ = $.template(["input", [], []]);
                function f0(v23 /*: number */) /*: boolean */ {
                  const v24 /*: number */ = 2;
                  const v25 /*: number */ = $.intRemainder(v23, v24);
                  const v26 /*: number */ = 0;
                  const v27 /*: boolean */ = (v25 === v26);
                  return v27;
                }
                function f1(s /*: Scope */, v0 /*: Tracked<number> */) /*: Html */ {
                  const v1 /*: number */ = 0;
                  const v2 /*: Tracked<Readonly<[number, Fn<[Fn<[number], number>], Readonly<[]>>]>> */ = $.state(s, 2, v1);
                  const v3 /*: Tracked<number> */ = $.memo(s, [v2], () => $.read(v2)[0]);
                  const v4 /*: Fn<[Fn<[number], number>], Readonly<[]>> */ = $.read(v2)[1];
                  const v12 /*: Fn<[T_PointerEvent], Readonly<[]>> */ = ((v11 /*: Fn<[Fn<[number], number>], Readonly<[]>> */) => (v5 /*: T_PointerEvent */) /*: Readonly<[]> */ => {
                    const v9 /*: Fn<[number], number> */ = (v6 /*: number */) /*: number */ => {
                      const v7 /*: number */ = 1;
                      const v8 /*: number */ = ((v6 + v7) | 0);
                      return v8;
                    };
                    const v10 /*: Readonly<[]> */ = v11(v9);
                    return v10;
                  })(v4);
                  const v15 /*: () => DomElement */ = $.lazy(() => {
                    const v15 /*: DomElement */ = t0();
                    $.onClick(v15, v12);
                    return v15;
                  });
                  const v16 /*: () => boolean */ = () => f0($.read(v0));
                  const v17 /*: () => DomElement */ = $.lazy(() => {
                    const v17 /*: DomElement */ = t1();
                    $.effect(s, [v0], (last /*: boolean | void */) => {
                      const next = v16();
                      if (next !== last) v17.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v17;
                  });
                  const v18 /*: () => boolean */ = () => f0($.read(v3));
                  const v19 /*: () => DomElement */ = $.lazy(() => {
                    const v19 /*: DomElement */ = t2();
                    $.effect(s, [v3], (last /*: boolean | void */) => {
                      const next = v18();
                      if (next !== last) v19.toggleAttribute("disabled", next);
                      return next;
                    });
                    return v19;
                  });
                  const v20 /*: Html */ = [v15, v17, v19];
                  return v20;
                }
                export const islands = {
                  "1": (s /*: Scope */, args /*: Readonly<[number]> */) /*: Html */ => f1(s, $.constant(args[0])),
                };
            "#]],
        );
    }
}
