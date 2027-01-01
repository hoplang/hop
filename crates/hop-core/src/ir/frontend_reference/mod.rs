use std::fmt::Write as _;

use crate::display::join;
use crate::hop::typing::{Constructor, Literal, Pattern};
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::{
    ArrayLoopKind, FlatBlock, FlatOp, FlatPattern, FlatProgram, OptionMapKind,
};
use crate::ir::flat_to_js::printer::Printer;
use crate::ir::flat_to_js::{data_op, js_string};
use crate::ir::flat_type::IrModifier;
use crate::ir::value_id::ValueId;

pub const REFERENCE_MODULE: (&str, &str) = ("reference.js", include_str!("reference.js"));

pub fn emit_reference(program: &FlatProgram, entrypoint: EntrypointId) -> String {
    let mut out = Printer::default();
    out.line("import * as $ from \"./stdlib.js\";");
    out.line("import * as reference from \"./reference.js\";");
    for function in &program.functions {
        if function.modifier == IrModifier::Test {
            continue;
        }
        let mut parameters = String::new();
        for parameter in &function.parameters {
            write!(parameters, ", {}", parameter.binder.var).unwrap();
        }
        out.line(format!(
            "function f{}(s{parameters}) {{",
            function.function.id
        ));
        out.nest(|out| block(out, &function.body, "return"));
        out.line("}");
    }
    for lambda in &program.lambdas {
        if lambda.modifier == IrModifier::Test {
            continue;
        }
        let captures = join(lambda.captures.iter().map(|capture| capture.var), ", ");
        let mut parameters = String::new();
        for parameter in &lambda.parameters {
            write!(parameters, ", {}", parameter.var).unwrap();
        }
        out.line(format!(
            "const {} = ({captures}) => reference.lambda({}, (s{parameters}) => {{",
            lambda.id,
            lambda.id.index()
        ));
        out.nest(|out| block(out, &lambda.body, "return"));
        out.line("});");
    }
    let entry = &program.entrypoints[entrypoint.index()];
    out.line("export function entry(s, args) {");
    out.nest(|out| {
        for parameter in &entry.parameters {
            out.line(format!(
                "const {} = args[{}];",
                parameter.binder.var,
                js_string(parameter.name.as_str())
            ));
        }
        block(out, &entry.body, "return");
    });
    out.line("}");
    out.finish()
}

fn block(out: &mut Printer, block: &FlatBlock, result: &str) {
    for binding in &block.bindings {
        op(out, binding.binder.var, &binding.op);
    }
    out.line(format!("{result} {};", block.result));
}

fn op(out: &mut Printer, var: ValueId, op: &FlatOp) {
    let site = var.index();
    match op {
        FlatOp::Data(op) => out.line(format!(
            "const {var} = {};",
            data_op(&|var| var.to_string(), op)
        )),
        FlatOp::Call(id, args) | FlatOp::Island(id, args) => {
            let mut args_text = String::new();
            for arg in args {
                write!(args_text, ", {arg}").unwrap();
            }
            out.line(format!(
                "const {var} = f{id}(reference.step(s, {{ kind: \"call\", site: {site} }}){args_text});"
            ));
        }
        FlatOp::Match(match_) => {
            out.line(format!("let {var};"));
            for (index, arm) in match_.arms.iter().enumerate() {
                let mut tests = Vec::new();
                let mut binds = Vec::new();
                pattern(
                    &match_.subject.to_string(),
                    &arm.pattern,
                    &mut tests,
                    &mut binds,
                );
                let test = match tests.is_empty() {
                    true => "true".to_string(),
                    false => tests.join(" && "),
                };
                match index {
                    0 => out.line(format!("if ({test}) {{")),
                    _ => out.line(format!("}} else if ({test}) {{")),
                }
                out.nest(|out| {
                    binds.iter().for_each(|bind| out.line(bind));
                    out.line(format!("{var} = ((s) => {{"));
                    out.nest(|out| block(out, &arm.body, "return"));
                    out.line(format!(
                        "}})(reference.step(s, {{ kind: \"arm\", site: {site}, arm: {index} }}));"
                    ));
                });
            }
            out.line("}");
        }
        FlatOp::State(initial) => {
            out.line(format!(
                "const {var} = reference.state(s, {site}, {initial});"
            ));
        }
        FlatOp::Interval(period, handler) => out.line(format!(
            "const {var} = reference.interval(s, {site}, {period}, {handler});"
        )),
        FlatOp::KeydownListener(handler) => out.line(format!(
            "const {var} = reference.keydownListener(s, {site}, {handler});"
        )),
        FlatOp::AssertEq(..) => unreachable!("only a test asserts, and no test is emitted"),
        FlatOp::HtmlText(text) => {
            out.line(format!("const {var} = {};", js_string(text.as_str())));
        }
        FlatOp::HtmlEscape(string) => out.line(format!("const {var} = {string};")),
        FlatOp::HtmlConcat(parts) => out.line(format!("const {var} = [{}];", join(parts, ", "))),
        FlatOp::HtmlSlot(content) => out.line(format!("const {var} = [{content}];")),
        FlatOp::HtmlSeparator => out.line(format!("const {var} = [];")),
        FlatOp::HtmlElement(element) => {
            out.line(format!("const {var} = {};", element_call(site, element)));
        }
        FlatOp::HtmlFor(for_) => {
            let item = for_
                .var
                .as_ref()
                .map_or("_".to_string(), |binder| binder.var.to_string());
            let key = for_.key.map_or("null".to_string(), |key| key.to_string());
            out.line(format!(
                "const {var} = reference.each(s, {site}, {}, {key}, (s, {item}) => {{",
                for_.array
            ));
            out.nest(|out| block(out, &for_.body, "return"));
            out.line("});");
        }
        FlatOp::ArrayLoop(loop_) => {
            let call = match loop_.kind {
                ArrayLoopKind::Filter => format!("{}.filter(", loop_.array),
                ArrayLoopKind::Map => format!("{}.map(", loop_.array),
                ArrayLoopKind::All => format!("{}.every(", loop_.array),
                ArrayLoopKind::Any => format!("{}.some(", loop_.array),
                ArrayLoopKind::Find => format!("$.arrayFind({}, ", loop_.array),
            };
            out.line(format!("const {var} = {call}({}) => {{", loop_.var.var));
            out.nest(|out| block(out, &loop_.body, "return"));
            out.line("});");
        }
        FlatOp::ArrayFold(fold) => {
            out.line(format!(
                "const {var} = {}.reduce(({}, {}) => {{",
                fold.array, fold.acc.var, fold.var.var
            ));
            out.nest(|out| block(out, &fold.body, "return"));
            out.line(format!("}}, {});", fold.init));
        }
        FlatOp::OptionMap(map) => {
            let helper = match map.kind {
                OptionMapKind::Map => "$.optionMap",
                OptionMapKind::AndThen => "$.optionAndThen",
            };
            out.line(format!(
                "const {var} = {helper}({}, ({}) => {{",
                map.option, map.var.var
            ));
            out.nest(|out| block(out, &map.body, "return"));
            out.line("});");
        }
        FlatOp::Lambda(id, captures) => {
            out.line(format!("const {var} = {id}({});", join(captures, ", ")));
        }
        FlatOp::Apply(closure, args) => {
            let mut args_text = String::new();
            for arg in args {
                write!(args_text, ", {arg}").unwrap();
            }
            out.line(format!(
                "const {var} = reference.apply(s, {site}, {closure}{args_text});"
            ));
        }
    }
}

fn pattern(path: &str, pattern: &FlatPattern, tests: &mut Vec<String>, binds: &mut Vec<String>) {
    let Pattern::Constructor {
        constructor,
        args,
        fields,
    } = pattern
    else {
        if let Pattern::Binding(binder) = pattern {
            binds.push(format!("const {} = {path};", binder.var));
        }
        return;
    };
    match constructor {
        Constructor::BoolTrue => tests.push(path.to_string()),
        Constructor::BoolFalse => tests.push(format!("!{path}")),
        Constructor::OptionSome => {
            tests.push(format!("{path}._tag === \"Some\""));
            self::pattern(&format!("{path}.value"), &args[0], tests, binds);
        }
        Constructor::OptionNone => tests.push(format!("{path}._tag === \"None\"")),
        Constructor::EnumVariant { variant_name, .. } => {
            tests.push(format!(
                "{path}._tag === {}",
                js_string(variant_name.as_str())
            ));
        }
        Constructor::Record { .. } => {}
        Constructor::Tuple => {
            for (index, arg) in args.iter().enumerate() {
                self::pattern(&format!("{path}[{index}]"), arg, tests, binds);
            }
        }
        Constructor::Literal(Literal::Int(value)) => tests.push(format!("{path} === {value}")),
        Constructor::Literal(Literal::String(value)) => {
            tests.push(format!("{path} === {}", js_string(value.as_str())));
        }
    }
    for field in fields {
        let path = format!("{path}[{}]", js_string(field.name.as_str()));
        self::pattern(&path, &field.pattern, tests, binds);
    }
}

fn element_call(site: usize, element: &FlatHtmlElement) -> String {
    let mut fields = vec![format!("tag: {}", js_string(element.element.as_str()))];
    if element.element.is_svg() {
        fields.push("svg: true".to_string());
    }
    if !element.attributes.is_empty() {
        let attributes = element.attributes.iter().map(|(name, attribute)| {
            let name = js_string(name.as_str());
            match attribute {
                FlatAttribute::Value(value) => format!("[{name}, {value}]"),
                FlatAttribute::Presence(present) => format!("[{name}, {present} ? \"\" : null]"),
                FlatAttribute::Constant(value) => format!(
                    "[{name}, {}]",
                    js_string(value.as_ref().map_or("", |value| value.as_str()))
                ),
            }
        });
        fields.push(format!("attributes: [{}]", join(attributes, ", ")));
    }
    for (field, var) in [
        ("children", element.children),
        ("value", element.value),
        ("checked", element.checked),
        ("onClick", element.on_click),
        ("onInput", element.on_input),
        ("onKeydown", element.on_keydown),
        ("onFocusin", element.on_focusin),
        ("onFocusout", element.on_focusout),
    ] {
        if let Some(var) = var {
            fields.push(format!("{field}: {var}"));
        }
    }
    format!("reference.element(s, {site}, {{ {} }})", fields.join(", "))
}
