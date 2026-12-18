use std::collections::{BTreeSet, HashMap};

use indoc::indoc;
use pretty::{Arena, DocAllocator};

use super::Doc;
use super::transpiler::Transpiler;
use crate::hop::typing::Literal;
use crate::ir::flat_program::ArrayLoopKind;
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_function::IrFunction;
use crate::ir::ir_lambda::IrLambda;
use crate::ir::ir_parameter::IrParameter;
use crate::ir::value_id::ValueId;
use crate::ir::writer_program::{
    WriterArrayFold, WriterArrayLoop, WriterBlock, WriterFunctionBody, WriterFunctionDeclaration,
    WriterOp, WriterPageDeclaration, WriterProgram, WriterStmt,
};
use crate::ir::writer_switch::{WriterEnumMatchArm, WriterEnumPattern, WriterSwitch};
use crate::ir::writer_type::{WriterEnum, WriterRecord, WriterResult, WriterSignature, WriterType};
use crate::symbols::field_name::FieldName;
use crate::symbols::type_name::TypeName;

fn name_ident(name: ValueId) -> String {
    format!("v_{}", name.index())
}

fn transpile_param_binding<'a>(
    arena: &'a Arena<'a>,
    param: &'a IrParameter<WriterType>,
) -> Doc<'a> {
    arena
        .text(param.name().as_str())
        .append(arena.text(": "))
        .append(arena.text(name_ident(param.binder.var)))
}

fn function_ident(function: &IrFunction) -> String {
    format!(
        "render{}_{}",
        function.name.to_pascal_case(),
        function.id.index()
    )
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum NeededHelper {
    Option,
    ArrayFind,
    Equals,
    FloatToInt,
    EncodeUriComponent,
    StringLength,
    StringSlice,
    UrlFilter,
    EscapeHtml,
    EncodedFloat,
    EncodedString,
}

pub struct TsTranspiler {
    needed_helpers: BTreeSet<NeededHelper>,
    name_types: HashMap<ValueId, WriterType>,
    subjects: usize,
}

impl TsTranspiler {
    pub fn new() -> Self {
        Self {
            needed_helpers: BTreeSet::new(),
            name_types: HashMap::new(),
            subjects: 0,
        }
    }

    fn bind_subject<'a>(&mut self, arena: &'a Arena<'a>, subject: ValueId) -> (String, Doc<'a>) {
        let name = format!("s_{}", self.subjects);
        self.subjects += 1;
        let typ = self.name_types[&subject].clone();
        let binding = arena
            .text("const ")
            .append(arena.text(name.clone()))
            .append(arena.text(": "))
            .append(self.transpile_type(arena, &typ))
            .append(arena.text(" = "))
            .append(arena.text(name_ident(subject)))
            .append(arena.text(";"))
            .append(arena.hardline());
        (name, binding)
    }

    fn escape_string(&mut self, s: &str) -> String {
        s.replace('\\', "\\\\")
            .replace('"', "\\\"")
            .replace('\n', "\\n")
            .replace('\r', "\\r")
            .replace('\t', "\\t")
    }

    fn quote_string(&mut self, s: &str) -> String {
        format!("\"{}\"", self.escape_string(s))
    }

    fn transpile_parameter_list<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        parameters: &'a [IrParameter<WriterType>],
    ) -> Doc<'a> {
        for param in parameters {
            self.name_types
                .insert(param.binder.var, param.binder.typ.clone());
        }
        if parameters.is_empty() {
            return arena.nil();
        }
        let binding_docs: Vec<_> = parameters
            .iter()
            .map(|param| transpile_param_binding(arena, param))
            .collect();
        let type_docs: Vec<_> = parameters
            .iter()
            .map(|param| {
                arena
                    .text(param.name().as_str())
                    .append(arena.text(": "))
                    .append(self.transpile_type(arena, &param.binder.typ))
            })
            .collect();
        let bindings = arena.intersperse(binding_docs, arena.text(",").append(arena.line()));
        let types = arena.intersperse(type_docs, arena.text(",").append(arena.line()));
        arena
            .text("{")
            .append(arena.line_().append(bindings).nest(4))
            .append(arena.line_())
            .append(arena.text("}: {"))
            .append(arena.line_().append(types).nest(4))
            .append(arena.line_())
            .append(arena.text("}"))
            .group()
    }

    fn transpile_field_object<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        variant_name: Option<&'a str>,
        fields: &'a [(FieldName, ValueId)],
    ) -> Doc<'a> {
        let tag_doc = variant_name.map(|name| arena.text(format!("_tag: \"{name}\"")));
        let field_docs: Vec<_> = tag_doc
            .into_iter()
            .chain(fields.iter().map(|(name, value)| {
                arena
                    .text(name.as_str())
                    .append(arena.text(": "))
                    .append(arena.text(name_ident(*value)))
            }))
            .collect();
        if field_docs.is_empty() {
            return arena.text("{}");
        }
        arena
            .text("{")
            .append(
                arena
                    .line_()
                    .append(arena.intersperse(field_docs, arena.text(",").append(arena.line())))
                    .nest(4),
            )
            .append(arena.line_())
            .append(arena.text("}"))
            .group()
    }

    fn transpile_arguments<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        base: Doc<'a>,
        args: &'a [ValueId],
    ) -> Doc<'a> {
        let arg_docs: Vec<_> = args
            .iter()
            .map(|arg| arena.text(name_ident(*arg)))
            .collect();
        base.append(arena.intersperse(arg_docs, arena.text(", ")))
            .append(arena.text(")"))
    }

    fn transpile_function_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        parameters: &[WriterType],
        result: Doc<'a>,
    ) -> Doc<'a> {
        let param_docs: Vec<_> = parameters
            .iter()
            .enumerate()
            .map(|(index, typ)| {
                arena
                    .text(format!("a{index}: "))
                    .append(self.transpile_type(arena, typ))
            })
            .collect();
        arena
            .text("(")
            .append(arena.intersperse(param_docs, arena.text(", ")))
            .append(arena.text(") => "))
            .append(result)
    }

    fn transpile_block<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        statements: &'a [WriterStmt],
    ) -> Doc<'a> {
        if statements.is_empty() {
            return arena.nil();
        }
        arena
            .nil()
            .append(arena.hardline())
            .append(self.transpile_statements(arena, statements))
            .append(arena.hardline())
            .nest(4)
    }

    fn transpile_enum_cases<'a, Body>(
        &mut self,
        arena: &'a Arena<'a>,
        subject: ValueId,
        arms: &'a [WriterEnumMatchArm<Body>],
        mut body: impl FnMut(&mut Self, &'a Body) -> Doc<'a>,
        tail: &'static str,
    ) -> Doc<'a> {
        let (subject_name, subject_binding) = self.bind_subject(arena, subject);
        let tail_doc = if tail.is_empty() {
            arena.nil()
        } else {
            arena.hardline().append(arena.text(tail))
        };
        let case_docs: Vec<_> = arms
            .iter()
            .map(|arm| {
                let WriterEnumPattern::Variant { variant_name, .. } = &arm.pattern;
                for (_, binder) in &arm.bindings {
                    self.name_types.insert(binder.var, binder.typ.clone());
                }
                let bindings_doc = if arm.bindings.is_empty() {
                    arena.nil()
                } else {
                    let destructure_docs: Vec<_> = arm
                        .bindings
                        .iter()
                        .map(|(field, binder)| {
                            arena
                                .text(field.as_str())
                                .append(arena.text(": "))
                                .append(arena.text(name_ident(binder.var)))
                        })
                        .collect();
                    arena
                        .text("const { ")
                        .append(arena.intersperse(destructure_docs, arena.text(", ")))
                        .append(arena.text(" } = "))
                        .append(arena.text(subject_name.clone()))
                        .append(arena.text(";"))
                        .append(arena.hardline())
                };
                arena
                    .text("case \"")
                    .append(arena.text(variant_name.as_str()))
                    .append(arena.text("\": {"))
                    .append(
                        arena
                            .hardline()
                            .append(bindings_doc)
                            .append(body(self, &arm.body))
                            .append(tail_doc.clone())
                            .nest(4),
                    )
                    .append(arena.hardline())
                    .append(arena.text("}"))
            })
            .collect();
        subject_binding
            .append(arena.text("switch ("))
            .append(arena.text(subject_name))
            .append(arena.text("._tag) {"))
            .append(
                arena
                    .hardline()
                    .append(arena.intersperse(case_docs, arena.hardline()))
                    .nest(4),
            )
            .append(arena.hardline())
            .append(arena.text("}"))
    }

    fn transpile_option_cases<'a, Body>(
        &mut self,
        arena: &'a Arena<'a>,
        subject: ValueId,
        some_arm_binding: Option<&'a IrBinder<WriterType>>,
        some_arm_body: &'a Body,
        none_arm_body: &'a Body,
        mut body: impl FnMut(&mut Self, &'a Body) -> Doc<'a>,
        tail: &'static str,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::Option);
        let (subject_name, subject_binding) = self.bind_subject(arena, subject);
        let tail_doc = if tail.is_empty() {
            arena.nil()
        } else {
            arena.hardline().append(arena.text(tail))
        };
        let binding_doc = match some_arm_binding {
            Some(binder) => {
                self.name_types.insert(binder.var, binder.typ.clone());
                arena
                    .text("const ")
                    .append(arena.text(name_ident(binder.var)))
                    .append(arena.text(" = "))
                    .append(arena.text(subject_name.clone()))
                    .append(arena.text(".value;"))
                    .append(arena.hardline())
            }
            None => arena.nil(),
        };
        let some_case = arena
            .text("case \"Some\": {")
            .append(
                arena
                    .hardline()
                    .append(binding_doc)
                    .append(body(self, some_arm_body))
                    .append(tail_doc.clone())
                    .nest(4),
            )
            .append(arena.hardline())
            .append(arena.text("}"));
        let none_case = arena
            .text("case \"None\": {")
            .append(
                arena
                    .hardline()
                    .append(body(self, none_arm_body))
                    .append(tail_doc)
                    .nest(4),
            )
            .append(arena.hardline())
            .append(arena.text("}"));
        subject_binding
            .append(arena.text("switch ("))
            .append(arena.text(subject_name))
            .append(arena.text("._tag) {"))
            .append(
                arena
                    .hardline()
                    .append(some_case)
                    .append(arena.hardline())
                    .append(none_case)
                    .nest(4),
            )
            .append(arena.hardline())
            .append(arena.text("}"))
    }

    fn transpile_iife<'a>(&mut self, arena: &'a Arena<'a>, body: Doc<'a>) -> Doc<'a> {
        arena
            .text("(() => {")
            .append(arena.hardline().append(body).nest(4))
            .append(arena.hardline())
            .append(arena.text("})()"))
    }
}

impl Default for TsTranspiler {
    fn default() -> Self {
        Self::new()
    }
}

impl Transpiler for TsTranspiler {
    fn name_type(&self, name: ValueId) -> &WriterType {
        self.name_types
            .get(&name)
            .unwrap_or_else(|| unreachable!("every name records its type, and {name:?} has none"))
    }

    fn transpile_program(&mut self, program: &WriterProgram) -> String {
        self.needed_helpers.clear();
        self.name_types.clear();
        self.subjects = 0;

        let arena = &Arena::new();
        let pages = &program.pages;
        let mut result = arena.nil();

        for WriterEnum {
            name: enum_name,
            variants,
        } in &program.types.enums
        {
            let declaration = arena
                .text("export type ")
                .append(arena.text(enum_name.as_str()))
                .append(arena.text(" ="));
            result = result.append(if variants.is_empty() {
                declaration.append(arena.text(" never;"))
            } else {
                let variant_docs: Vec<_> = variants
                    .iter()
                    .map(|variant| {
                        let field_docs: Vec<_> = variant
                            .fields
                            .iter()
                            .map(|field| {
                                arena
                                    .text(", readonly ")
                                    .append(arena.text(field.name.as_str()))
                                    .append(arena.text(": "))
                                    .append(self.transpile_type(arena, &field.typ))
                            })
                            .collect();
                        arena
                            .hardline()
                            .append(arena.text("| { readonly _tag: \""))
                            .append(arena.text(variant.name.as_str()))
                            .append(arena.text("\""))
                            .append(arena.concat(field_docs))
                            .append(arena.text(" }"))
                    })
                    .collect();
                declaration
                    .append(arena.concat(variant_docs).nest(4))
                    .append(arena.text(";"))
            });
            result = result.append(arena.hardline()).append(arena.hardline());
        }

        for WriterRecord {
            name: record_name,
            fields,
        } in &program.types.records
        {
            let declaration = arena
                .text("export type ")
                .append(arena.text(record_name.as_str()))
                .append(arena.text(" = "));
            result = result.append(if fields.is_empty() {
                declaration.append(arena.text("{ readonly [key: string]: never };"))
            } else {
                let field_docs: Vec<_> = fields
                    .iter()
                    .map(|field| {
                        arena
                            .hardline()
                            .append(arena.text("readonly "))
                            .append(arena.text(field.name.as_str()))
                            .append(arena.text(": "))
                            .append(self.transpile_type(arena, &field.typ))
                            .append(arena.text(","))
                    })
                    .collect();
                declaration
                    .append(arena.text("{"))
                    .append(arena.concat(field_docs).nest(4))
                    .append(arena.hardline())
                    .append(arena.text("};"))
            });
            result = result.append(arena.hardline()).append(arena.hardline());
        }

        for function in &program.functions {
            result = result
                .append(self.transpile_function_def(arena, function))
                .append(arena.hardline())
                .append(arena.hardline());
        }

        let page_docs: Vec<_> = pages
            .iter()
            .map(|page| self.transpile_page(arena, &page.name, page))
            .collect();
        result =
            result.append(arena.intersperse(page_docs, arena.hardline().append(arena.hardline())));

        let mut output = String::from(indoc! {r#"
            // This file is generated by the hop compiler.
            // It is not intended for manual editing.
        "#});
        output.push('\n');
        for helper in &self.needed_helpers {
            output.push_str(match helper {
                NeededHelper::Option => indoc! {r#"
                    export type Option<T> =
                        | { readonly _tag: "Some", readonly value: T }
                        | { readonly _tag: "None" };
                "#},
                NeededHelper::ArrayFind => indoc! {r#"
                    function arrayFind<T>(array: readonly T[], test: (item: T) => boolean): Option<T> {
                        for (const item of array) {
                            if (test(item)) return { _tag: "Some", value: item };
                        }
                        return { _tag: "None" };
                    }
                "#},
                NeededHelper::Equals => indoc! {r#"
                    function equals(a: unknown, b: unknown): boolean {
                        if (a === b) return true;
                        if (typeof a !== "object" || typeof b !== "object" || a === null || b === null) return false;
                        if (globalThis.Array.isArray(a)) {
                            return globalThis.Array.isArray(b) && a.length === b.length && a.every((x, i) => equals(x, b[i]));
                        }
                        if (globalThis.Array.isArray(b)) return false;
                        const x = a as { readonly [key: string]: unknown };
                        const y = b as { readonly [key: string]: unknown };
                        return globalThis.Object.keys(x).every((key) => equals(x[key], y[key]));
                    }
                "#},
                NeededHelper::FloatToInt => indoc! {r#"
                    function floatToInt(f: number): number {
                        return globalThis.Math.max(-2147483648, globalThis.Math.min(2147483647, f)) | 0;
                    }
                "#},
                NeededHelper::EncodeUriComponent => indoc! {r#"
                    function encodeUriComponent(string: string): string {
                        const encoded = encodeURIComponent(string);
                        let out = "";
                        let start = 0;
                        for (let i = 0; i < encoded.length; i++) {
                            let escape: string;
                            switch (encoded.charCodeAt(i)) {
                                case 33: escape = "%21"; break;
                                case 39: escape = "%27"; break;
                                case 40: escape = "%28"; break;
                                case 41: escape = "%29"; break;
                                case 42: escape = "%2A"; break;
                                default: continue;
                            }
                            out += encoded.slice(start, i) + escape;
                            start = i + 1;
                        }
                        return start === 0 ? encoded : out + encoded.slice(start);
                    }
                "#},
                NeededHelper::StringLength => indoc! {r#"
                    function stringLength(string: string): number {
                        let length = string.length;
                        for (let i = 0; i < string.length; i++) {
                            const code = string.charCodeAt(i);
                            if (code >= 0xdc00 && code <= 0xdfff) length--;
                        }
                        return length;
                    }
                "#},
                NeededHelper::StringSlice => indoc! {r#"
                    function stringSlice(string: string, start: number, end: number): string {
                        let unit = 0;
                        let scalar = 0;
                        for (; scalar < start && unit < string.length; scalar++) {
                            const code = string.charCodeAt(unit);
                            unit += code >= 0xd800 && code <= 0xdbff ? 2 : 1;
                        }
                        const from = unit;
                        for (; scalar < end && unit < string.length; scalar++) {
                            const code = string.charCodeAt(unit);
                            unit += code >= 0xd800 && code <= 0xdbff ? 2 : 1;
                        }
                        return string.slice(from, unit);
                    }
                "#},
                NeededHelper::UrlFilter => indoc! {r#"
                    function urlFilter(url: string): string {
                        const scheme = "javascript:";
                        let i = 0;
                        while (i < url.length && url.charCodeAt(i) <= 32) i++;
                        let matched = 0;
                        for (; i < url.length && matched < scheme.length; i++) {
                            let code = url.charCodeAt(i);
                            if (code === 9 || code === 10 || code === 13) continue;
                            if (code >= 65 && code <= 90) code |= 32;
                            if (code !== scheme.charCodeAt(matched)) return url;
                            matched++;
                        }
                        return matched === scheme.length ? "about:invalid#unsafe-url" : url;
                    }
                "#},
                NeededHelper::EscapeHtml => indoc! {r#"
                    function escapeHtml(str: string): string {
                        return str
                            .replace(/&/g, '&amp;')
                            .replace(/</g, '&lt;')
                            .replace(/>/g, '&gt;')
                            .replace(/"/g, '&quot;')
                            .replace(/\r/g, '&#13;');
                    }
                "#},
                NeededHelper::EncodedFloat => indoc! {r#"
                    function encodedFloat(f: number): string {
                        if (globalThis.Number.isNaN(f)) return '"7ff8000000000000"';
                        const view = new globalThis.DataView(new globalThis.ArrayBuffer(8));
                        view.setFloat64(0, f);
                        return '"' + view.getUint32(0).toString(16).padStart(8, "0") + view.getUint32(4).toString(16).padStart(8, "0") + '"';
                    }
                "#},
                NeededHelper::EncodedString => indoc! {r#"
                    function encodedString(str: string): string {
                        return globalThis.JSON.stringify(str).replace(/</g, "\\u003c").replace(/>/g, "\\u003e");
                    }
                "#},
            });
            output.push('\n');
        }
        output.push_str(&result.pretty(80).to_string());
        if !output.ends_with('\n') {
            output.push('\n');
        }
        output
    }

    fn transpile_page<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: &'a TypeName,
        page: &'a WriterPageDeclaration,
    ) -> Doc<'a> {
        let parameters = self.transpile_parameter_list(arena, &page.parameters);
        arena
            .text("export function ")
            .append(arena.text(name.as_ref()))
            .append(arena.text("("))
            .append(parameters)
            .append(arena.text("): string {"))
            .append(
                arena
                    .nil()
                    .append(arena.line())
                    .append(arena.text("let output: string = \"\";"))
                    .append(arena.line())
                    .append(self.transpile_statements(arena, &page.body))
                    .append(arena.line())
                    .append(arena.text("return output;"))
                    .append(arena.line())
                    .nest(4),
            )
            .append(arena.text("}"))
    }

    fn transpile_write_function_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        function: &'a IrFunction,
        args: &'a [ValueId],
    ) -> Doc<'a> {
        let base = arena
            .nil()
            .append(arena.text("output += "))
            .append(arena.text(function_ident(function)))
            .append(arena.text("("));
        self.transpile_arguments(arena, base, args)
            .append(arena.text(";"))
    }

    fn transpile_function_def<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        function: &'a WriterFunctionDeclaration,
    ) -> Doc<'a> {
        let param_docs: Vec<_> = function
            .parameters
            .iter()
            .map(|param| {
                self.name_types
                    .insert(param.binder.var, param.binder.typ.clone());
                arena
                    .text(name_ident(param.binder.var))
                    .append(arena.text(": "))
                    .append(self.transpile_type(arena, &param.binder.typ))
            })
            .collect();
        let head = arena
            .text("function ")
            .append(arena.text(function_ident(&function.function)))
            .append(arena.text("("))
            .append(arena.intersperse(param_docs, arena.text(", ")));

        match &function.body {
            WriterFunctionBody::Writes(statements) => {
                let body = arena
                    .nil()
                    .append(arena.line())
                    .append(arena.text("let output: string = \"\";"))
                    .append(arena.line())
                    .append(self.transpile_statements(arena, statements))
                    .append(arena.line())
                    .append(arena.text("return output;"))
                    .append(arena.line());

                head.append(arena.text("): string {"))
                    .append(body.nest(4))
                    .append(arena.text("}"))
            }
            WriterFunctionBody::Returns(block) => {
                let WriterResult::Returns(return_type) = &function.return_type else {
                    unreachable!("a function that returns has the type of a value as its result");
                };
                let return_type = self.transpile_type(arena, return_type);
                let body = self.transpile_value_block(arena, block);
                head.append(arena.text("): "))
                    .append(return_type)
                    .append(arena.text(" {"))
                    .append(
                        arena
                            .nil()
                            .append(arena.line())
                            .append(body)
                            .append(arena.line())
                            .nest(4),
                    )
                    .append(arena.text("}"))
            }
        }
    }

    fn transpile_function_call_value<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        function: &'a IrFunction,
        args: &'a [ValueId],
    ) -> Doc<'a> {
        let base = arena
            .nil()
            .append(arena.text(function_ident(function)))
            .append(arena.text("("));
        self.transpile_arguments(arena, base, args)
    }

    fn transpile_write_statement<'a>(&mut self, arena: &'a Arena<'a>, content: &'a str) -> Doc<'a> {
        arena
            .nil()
            .append(arena.text("output += "))
            .append(arena.text(self.quote_string(content)))
            .append(arena.text(";"))
    }

    fn transpile_write_string_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: ValueId,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::EscapeHtml);
        arena
            .nil()
            .append(arena.text("output += escapeHtml("))
            .append(arena.text(name_ident(name)))
            .append(arena.text(");"))
    }

    fn transpile_write_encoded_string_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: ValueId,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::EncodedString);
        arena.text(format!("output += encodedString({});", name_ident(name)))
    }

    fn transpile_write_encoded_float_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: ValueId,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::EncodedFloat);
        arena.text(format!("output += encodedFloat({});", name_ident(name)))
    }

    fn transpile_for_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        var: Option<&'a IrBinder<WriterType>>,
        array: ValueId,
        body: &'a [WriterStmt],
    ) -> Doc<'a> {
        let var_name = match var {
            Some(binder) => {
                self.name_types.insert(binder.var, binder.typ.clone());
                name_ident(binder.var)
            }
            None => "_".to_string(),
        };
        arena
            .text("for (const ")
            .append(arena.text(var_name))
            .append(arena.text(" of "))
            .append(arena.text(name_ident(array)))
            .append(arena.text(") {"))
            .append(self.transpile_block(arena, body))
            .append(arena.text("}"))
    }

    fn transpile_let_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        let_: &'a IrBinding<WriterType, WriterOp>,
    ) -> Doc<'a> {
        self.name_types
            .insert(let_.binder.var, let_.binder.typ.clone());
        let binding_type = self.transpile_type(arena, &let_.binder.typ);
        let value = self.transpile_op(arena, &let_.op, &let_.binder.typ);
        arena
            .text("const ")
            .append(arena.text(name_ident(let_.binder.var)))
            .append(arena.text(": "))
            .append(binding_type)
            .append(arena.text(" = "))
            .append(value)
            .append(arena.text(";"))
    }

    fn transpile_match_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        match_: &'a WriterSwitch<Vec<WriterStmt>>,
    ) -> Doc<'a> {
        match match_ {
            WriterSwitch::Bool {
                subject,
                true_body,
                false_body,
            } => {
                let if_doc = arena
                    .text("if (")
                    .append(arena.text(name_ident(*subject)))
                    .append(arena.text(" as boolean) {"))
                    .append(self.transpile_block(arena, true_body))
                    .append(arena.text("}"));
                if false_body.is_empty() {
                    if_doc
                } else {
                    if_doc
                        .append(arena.text(" else {"))
                        .append(self.transpile_block(arena, false_body))
                        .append(arena.text("}"))
                }
            }
            WriterSwitch::Option {
                subject,
                some_arm_binding,
                some_arm_body,
                none_arm_body,
            } => self.transpile_option_cases(
                arena,
                *subject,
                some_arm_binding.as_ref(),
                some_arm_body,
                none_arm_body,
                |this, body| this.transpile_statements(arena, body),
                "break;",
            ),
            WriterSwitch::Enum { subject, arms } => self.transpile_enum_cases(
                arena,
                *subject,
                arms,
                |this, body| this.transpile_statements(arena, body),
                "break;",
            ),
            WriterSwitch::Literal {
                subject,
                arms,
                fallback,
            } => {
                let mut doc = arena.nil();
                for (literal, body) in arms {
                    let (subject_type, literal) = match literal {
                        Literal::Int(value) => {
                            ("number", self.transpile_int_literal(arena, *value))
                        }
                        Literal::String(value) => {
                            ("string", self.transpile_string_literal(arena, value))
                        }
                    };
                    doc = doc
                        .append(arena.text("if (("))
                        .append(arena.text(name_ident(*subject)))
                        .append(arena.text(format!(" as {subject_type}) === ")))
                        .append(literal)
                        .append(arena.text(") {"))
                        .append(self.transpile_block(arena, body))
                        .append(arena.text("} else "));
                }
                doc.append(arena.text("{"))
                    .append(self.transpile_block(arena, fallback))
                    .append(arena.text("}"))
            }
        }
    }

    fn transpile_statements<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        statements: &'a [WriterStmt],
    ) -> Doc<'a> {
        let mut docs: Vec<Doc<'a>> = Vec::new();
        for stmt in statements {
            docs.push(self.transpile_statement(arena, stmt));
        }
        arena.intersperse(docs, arena.hardline())
    }

    fn transpile_value_block<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        block: &'a WriterBlock,
    ) -> Doc<'a> {
        let mut docs: Vec<Doc<'a>> = Vec::new();
        for let_ in &block.bindings {
            docs.push(self.transpile_let_statement(arena, let_));
        }
        docs.push(
            arena
                .text("return ")
                .append(arena.text(name_ident(block.result)))
                .append(arena.text(";")),
        );
        arena.intersperse(docs, arena.hardline())
    }

    fn transpile_field_access<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        record: ValueId,
        field: &'a FieldName,
    ) -> Doc<'a> {
        arena
            .nil()
            .append(arena.text(name_ident(record)))
            .append(arena.text("."))
            .append(arena.text(field.as_str()))
    }

    fn transpile_string_literal<'a>(&mut self, arena: &'a Arena<'a>, value: &'a str) -> Doc<'a> {
        arena.text(self.quote_string(value))
    }

    fn transpile_bool_literal<'a>(&mut self, arena: &'a Arena<'a>, value: bool) -> Doc<'a> {
        match value {
            true => arena.text("true as boolean"),
            false => arena.text("false as boolean"),
        }
    }

    fn transpile_float_literal<'a>(&mut self, arena: &'a Arena<'a>, value: f64) -> Doc<'a> {
        let text = if value.is_nan() {
            "globalThis.NaN".to_string()
        } else if value == f64::INFINITY {
            "globalThis.Infinity".to_string()
        } else if value == f64::NEG_INFINITY {
            "-globalThis.Infinity".to_string()
        } else {
            format!("{:?}", value)
        };
        arena.text(text)
    }

    fn transpile_int_literal<'a>(&mut self, arena: &'a Arena<'a>, value: i32) -> Doc<'a> {
        arena.text(value.to_string())
    }

    fn transpile_array_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        elements: &'a [ValueId],
        _elem_type: &'a WriterType,
    ) -> Doc<'a> {
        let elem_docs: Vec<_> = elements
            .iter()
            .map(|e| arena.text(name_ident(*e)))
            .collect();
        arena
            .nil()
            .append(arena.text("["))
            .append(arena.intersperse(elem_docs, arena.text(", ")))
            .append(arena.text("]"))
    }

    fn transpile_array_from_range<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a> {
        let start = name_ident(start);
        let end = name_ident(end);
        arena.text(format!(
            "globalThis.Array.from({{ length: {end} - {start} }}, (_, index) => {start} + index)"
        ))
    }

    fn transpile_array_from_range_inclusive<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a> {
        let start = name_ident(start);
        let end = name_ident(end);
        arena.text(format!(
            "globalThis.Array.from({{ length: {end} - {start} + 1 }}, (_, index) => {start} + index)"
        ))
    }

    fn transpile_tuple_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        elements: &'a [ValueId],
        _element_types: &'a [WriterType],
    ) -> Doc<'a> {
        let elem_docs: Vec<_> = elements
            .iter()
            .map(|e| arena.text(name_ident(*e)))
            .collect();
        arena
            .text("[")
            .append(arena.intersperse(elem_docs, arena.text(", ")))
            .append(arena.text("]"))
    }

    fn transpile_tuple_index<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        tuple: ValueId,
        index: usize,
    ) -> Doc<'a> {
        arena
            .text(name_ident(tuple))
            .append(arena.text("["))
            .append(arena.text(index.to_string()))
            .append(arena.text("]"))
    }

    fn transpile_record_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        _record_name: &'a str,
        fields: &'a [(FieldName, ValueId)],
    ) -> Doc<'a> {
        self.transpile_field_object(arena, None, fields)
    }

    fn transpile_enum_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        enum_name: &'a str,
        variant_name: &'a str,
        fields: &'a [(FieldName, ValueId)],
    ) -> Doc<'a> {
        self.transpile_field_object(arena, Some(variant_name), fields)
            .append(arena.text(" as "))
            .append(arena.text(enum_name))
    }

    fn transpile_string_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" === "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_bool_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" === "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_int_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" === "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_data_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::Equals);
        arena.text(format!(
            "equals({}, {})",
            name_ident(left),
            name_ident(right)
        ))
    }

    fn transpile_int_less_than<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" < "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_float_less_than<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" < "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_int_less_than_or_equal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" <= "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_float_less_than_or_equal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" <= "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_not<'a>(&mut self, arena: &'a Arena<'a>, operand: ValueId) -> Doc<'a> {
        arena.text("!").append(arena.text(name_ident(operand)))
    }

    fn transpile_int_negation<'a>(&mut self, arena: &'a Arena<'a>, operand: ValueId) -> Doc<'a> {
        arena
            .text("-")
            .append(arena.text(name_ident(operand)))
            .append(arena.text(" | 0"))
    }

    fn transpile_float_negation<'a>(&mut self, arena: &'a Arena<'a>, operand: ValueId) -> Doc<'a> {
        arena.text("-").append(arena.text(name_ident(operand)))
    }

    fn transpile_string_concat<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        parts: &'a [ValueId],
    ) -> Doc<'a> {
        if parts.is_empty() {
            return arena.text("\"\"");
        }
        arena.intersperse(
            parts.iter().map(|part| arena.text(name_ident(*part))),
            arena.text(" + "),
        )
    }

    fn transpile_int_add<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .nil()
            .append(arena.text("("))
            .append(arena.text(name_ident(left)))
            .append(arena.text(" + "))
            .append(arena.text(name_ident(right)))
            .append(arena.text(") | 0"))
    }

    fn transpile_float_add<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" + "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_int_subtract<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .nil()
            .append(arena.text("("))
            .append(arena.text(name_ident(left)))
            .append(arena.text(" - "))
            .append(arena.text(name_ident(right)))
            .append(arena.text(") | 0"))
    }

    fn transpile_float_subtract<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" - "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_int_multiply<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .nil()
            .append(arena.text("globalThis.Math.imul("))
            .append(arena.text(name_ident(left)))
            .append(arena.text(", "))
            .append(arena.text(name_ident(right)))
            .append(arena.text(")"))
    }

    fn transpile_float_multiply<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" * "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_int_divide<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        let (left, right) = (name_ident(left), name_ident(right));
        arena.text(format!(
            "({right} === 0 ? 0 : globalThis.Math.floor({left} / {right}) | 0)"
        ))
    }

    fn transpile_float_divide<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena
            .text(name_ident(left))
            .append(arena.text(" / "))
            .append(arena.text(name_ident(right)))
    }

    fn transpile_int_remainder<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        let (left, right) = (name_ident(left), name_ident(right));
        arena.text(format!(
            "({right} === 0 ? {left} : ({left} - {right} * globalThis.Math.floor({left} / {right})) | 0)"
        ))
    }

    fn transpile_option_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        value: Option<ValueId>,
        inner_type: &'a WriterType,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::Option);
        match value {
            Some(inner) => arena
                .text(format!(
                    "{{_tag: \"Some\", value: {}}} as Option<",
                    name_ident(inner)
                ))
                .append(self.transpile_type(arena, inner_type))
                .append(arena.text(">")),
            None => arena
                .text("{_tag: \"None\"} as Option<")
                .append(self.transpile_type(arena, inner_type))
                .append(arena.text(">")),
        }
    }

    fn transpile_match_value<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        match_: &'a WriterSwitch<WriterBlock>,
    ) -> Doc<'a> {
        match match_ {
            WriterSwitch::Bool {
                subject,
                true_body,
                false_body,
            } => {
                if true_body.bindings.is_empty() && false_body.bindings.is_empty() {
                    return arena
                        .text(name_ident(*subject))
                        .append(arena.text(" ? "))
                        .append(arena.text(name_ident(true_body.result)))
                        .append(arena.text(" : "))
                        .append(arena.text(name_ident(false_body.result)));
                }
                let body = arena
                    .text("if (")
                    .append(arena.text(name_ident(*subject)))
                    .append(arena.text(" as boolean) {"))
                    .append(
                        arena
                            .hardline()
                            .append(self.transpile_value_block(arena, true_body))
                            .nest(4),
                    )
                    .append(arena.hardline())
                    .append(arena.text("} else {"))
                    .append(
                        arena
                            .hardline()
                            .append(self.transpile_value_block(arena, false_body))
                            .nest(4),
                    )
                    .append(arena.hardline())
                    .append(arena.text("}"));
                self.transpile_iife(arena, body)
            }
            WriterSwitch::Option {
                subject,
                some_arm_binding,
                some_arm_body,
                none_arm_body,
            } => {
                let body = self.transpile_option_cases(
                    arena,
                    *subject,
                    some_arm_binding.as_ref(),
                    some_arm_body,
                    none_arm_body,
                    |this, block| this.transpile_value_block(arena, block),
                    "",
                );
                self.transpile_iife(arena, body)
            }
            WriterSwitch::Enum { subject, arms } => {
                let body = self.transpile_enum_cases(
                    arena,
                    *subject,
                    arms,
                    |this, block| this.transpile_value_block(arena, block),
                    "",
                );
                self.transpile_iife(arena, body)
            }
            WriterSwitch::Literal {
                subject,
                arms,
                fallback,
            } => {
                let mut body = arena.nil();
                for (literal, block) in arms {
                    let (subject_type, literal) = match literal {
                        Literal::Int(value) => {
                            ("number", self.transpile_int_literal(arena, *value))
                        }
                        Literal::String(value) => {
                            ("string", self.transpile_string_literal(arena, value))
                        }
                    };
                    body = body
                        .append(arena.text("if (("))
                        .append(arena.text(name_ident(*subject)))
                        .append(arena.text(format!(" as {subject_type}) === ")))
                        .append(literal)
                        .append(arena.text(") {"))
                        .append(
                            arena
                                .hardline()
                                .append(self.transpile_value_block(arena, block))
                                .nest(4),
                        )
                        .append(arena.hardline())
                        .append(arena.text("} else "));
                }
                let body = body
                    .append(arena.text("{"))
                    .append(
                        arena
                            .hardline()
                            .append(self.transpile_value_block(arena, fallback))
                            .nest(4),
                    )
                    .append(arena.hardline())
                    .append(arena.text("}"));
                self.transpile_iife(arena, body)
            }
        }
    }

    fn transpile_array_length<'a>(&mut self, arena: &'a Arena<'a>, array: ValueId) -> Doc<'a> {
        arena.text(name_ident(array)).append(arena.text(".length"))
    }

    fn transpile_string_contains<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        other: ValueId,
    ) -> Doc<'a> {
        arena.text(format!(
            "{}.includes({})",
            name_ident(string),
            name_ident(other)
        ))
    }

    fn transpile_string_starts_with<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        other: ValueId,
    ) -> Doc<'a> {
        arena.text(format!(
            "{}.startsWith({})",
            name_ident(string),
            name_ident(other)
        ))
    }

    fn transpile_string_ends_with<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        other: ValueId,
    ) -> Doc<'a> {
        arena.text(format!(
            "{}.endsWith({})",
            name_ident(string),
            name_ident(other)
        ))
    }

    fn transpile_string_length<'a>(&mut self, arena: &'a Arena<'a>, string: ValueId) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::StringLength);
        arena.text(format!("stringLength({})", name_ident(string)))
    }

    fn transpile_string_slice<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::StringSlice);
        arena.text(format!(
            "stringSlice({}, {}, {})",
            name_ident(string),
            name_ident(start),
            name_ident(end)
        ))
    }

    fn transpile_array_is_empty<'a>(&mut self, arena: &'a Arena<'a>, array: ValueId) -> Doc<'a> {
        arena
            .text(name_ident(array))
            .append(arena.text(".length === 0"))
    }

    fn transpile_array_get<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        array: ValueId,
        index: ValueId,
        element_type: &'a WriterType,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::Option);
        let array = name_ident(array);
        let index = name_ident(index);
        let element_type = self.transpile_type(arena, element_type);
        arena
            .text(format!(
                "0 <= {index} && {index} < {array}.length ? {{_tag: \"Some\", value: {array}[{index}]!}} as Option<"
            ))
            .append(element_type.clone())
            .append(arena.text("> : {_tag: \"None\"} as Option<"))
            .append(element_type)
            .append(arena.text(">"))
    }

    fn transpile_array_concat<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a> {
        arena.text(format!(
            "{}.concat({})",
            name_ident(left),
            name_ident(right)
        ))
    }

    fn transpile_array_slice<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        array: ValueId,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a> {
        arena.text(format!(
            "{}.slice(globalThis.Math.max({}, 0), globalThis.Math.max({}, 0))",
            name_ident(array),
            name_ident(start),
            name_ident(end)
        ))
    }

    fn transpile_array_loop<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        loop_: &'a WriterArrayLoop,
        typ: &'a WriterType,
    ) -> Doc<'a> {
        self.name_types.insert(loop_.var.var, loop_.var.typ.clone());
        let array = name_ident(loop_.array);
        let (call, result) = match (loop_.kind, typ) {
            (ArrayLoopKind::Filter, _) => (format!("{array}.filter("), arena.text("boolean")),
            (ArrayLoopKind::Map, WriterType::Array(result)) => {
                (format!("{array}.map("), self.transpile_type(arena, result))
            }
            (ArrayLoopKind::Map, _) => unreachable!("a map gives an Array"),
            (ArrayLoopKind::All, _) => (format!("{array}.every("), arena.text("boolean")),
            (ArrayLoopKind::Any, _) => (format!("{array}.some("), arena.text("boolean")),
            (ArrayLoopKind::Find, _) => {
                self.needed_helpers.insert(NeededHelper::Option);
                self.needed_helpers.insert(NeededHelper::ArrayFind);
                (format!("arrayFind({array}, "), arena.text("boolean"))
            }
        };
        arena
            .text(format!("{call}({}: ", name_ident(loop_.var.var)))
            .append(self.transpile_type(arena, &loop_.var.typ))
            .append(arena.text("): "))
            .append(result)
            .append(arena.text(" => {"))
            .append(
                arena
                    .hardline()
                    .append(self.transpile_value_block(arena, &loop_.body))
                    .nest(4),
            )
            .append(arena.hardline())
            .append(arena.text("})"))
    }

    fn transpile_array_fold<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        fold: &'a WriterArrayFold,
        typ: &'a WriterType,
    ) -> Doc<'a> {
        self.name_types.insert(fold.acc.var, fold.acc.typ.clone());
        self.name_types.insert(fold.var.var, fold.var.typ.clone());
        arena
            .text(format!(
                "{}.reduce(({}: ",
                name_ident(fold.array),
                name_ident(fold.acc.var)
            ))
            .append(self.transpile_type(arena, &fold.acc.typ))
            .append(arena.text(format!(", {}: ", name_ident(fold.var.var))))
            .append(self.transpile_type(arena, &fold.var.typ))
            .append(arena.text("): "))
            .append(self.transpile_type(arena, typ))
            .append(arena.text(" => {"))
            .append(
                arena
                    .hardline()
                    .append(self.transpile_value_block(arena, &fold.body))
                    .nest(4),
            )
            .append(arena.hardline())
            .append(arena.text(format!("}}, {})", name_ident(fold.init))))
    }

    fn transpile_array_enumerate<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        array: ValueId,
        element_type: &'a WriterType,
    ) -> Doc<'a> {
        arena
            .text(name_ident(array))
            .append(arena.text(".map((element, index): [number, "))
            .append(self.transpile_type(arena, element_type))
            .append(arena.text("] => [index, element])"))
    }

    fn transpile_int_to_string<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a> {
        arena
            .text(name_ident(value))
            .append(arena.text(".toString()"))
    }

    fn transpile_url_filter<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::UrlFilter);
        arena
            .text("urlFilter(")
            .append(arena.text(name_ident(value)))
            .append(arena.text(")"))
    }

    fn transpile_encode_uri_component<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        value: ValueId,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::EncodeUriComponent);
        arena
            .text("encodeUriComponent(")
            .append(arena.text(name_ident(value)))
            .append(arena.text(")"))
    }

    fn transpile_float_to_int<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::FloatToInt);
        arena
            .text("floatToInt(")
            .append(arena.text(name_ident(value)))
            .append(arena.text(")"))
    }

    fn transpile_int_to_float<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a> {
        arena.text(name_ident(value))
    }

    fn transpile_bool_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a> {
        arena.text("boolean")
    }

    fn transpile_string_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a> {
        arena.text("string")
    }

    fn transpile_closure_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        signature: &WriterSignature,
    ) -> Doc<'a> {
        let result = match &signature.result {
            WriterResult::Writes => arena.text("string"),
            WriterResult::Returns(result) => self.transpile_type(arena, result),
        };
        self.transpile_function_type(arena, &signature.parameters, result)
    }

    fn transpile_lambda<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        lambda: &'a IrLambda<WriterType, WriterFunctionBody>,
        typ: &'a WriterType,
    ) -> Doc<'a> {
        let param_docs: Vec<_> = lambda
            .parameters
            .iter()
            .map(|param| {
                self.name_types.insert(param.var, param.typ.clone());
                arena
                    .text(name_ident(param.var))
                    .append(arena.text(": "))
                    .append(self.transpile_type(arena, &param.typ))
            })
            .collect();
        let head = arena
            .text("(")
            .append(arena.intersperse(param_docs, arena.text(", ")))
            .append(arena.text("): "));
        let (result, body) = match (&lambda.body, typ) {
            (WriterFunctionBody::Writes(statements), _) => (
                arena.text("string"),
                arena
                    .text("let output: string = \"\";")
                    .append(arena.hardline())
                    .append(self.transpile_statements(arena, statements))
                    .append(arena.hardline())
                    .append(arena.text("return output;")),
            ),
            (
                WriterFunctionBody::Returns(block),
                WriterType::Function(WriterSignature {
                    result: WriterResult::Returns(result),
                    ..
                }),
            ) => (
                self.transpile_type(arena, result),
                self.transpile_value_block(arena, block),
            ),
            (WriterFunctionBody::Returns(_), _) => {
                unreachable!("a lambda that returns has the type of a closure of a value")
            }
        };
        head.append(result)
            .append(arena.text(" => {"))
            .append(arena.hardline().append(body).nest(4))
            .append(arena.hardline())
            .append(arena.text("}"))
    }

    fn transpile_apply<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        closure: ValueId,
        args: &'a [ValueId],
    ) -> Doc<'a> {
        let base = arena.text(name_ident(closure)).append(arena.text("("));
        self.transpile_arguments(arena, base, args)
    }

    fn transpile_write_apply_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        closure: ValueId,
        args: &'a [ValueId],
    ) -> Doc<'a> {
        let base = arena
            .text("output += ")
            .append(arena.text(name_ident(closure)))
            .append(arena.text("("));
        self.transpile_arguments(arena, base, args)
            .append(arena.text(";"))
    }

    fn transpile_float_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a> {
        arena.text("number")
    }

    fn transpile_int_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a> {
        arena.text("number")
    }

    fn transpile_array_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        element_type: &WriterType,
    ) -> Doc<'a> {
        let element = self.transpile_type(arena, element_type);
        let element = match element_type {
            WriterType::Function(_) | WriterType::Array(_) | WriterType::Tuple(_) => {
                arena.text("(").append(element).append(arena.text(")"))
            }
            _ => element,
        };
        arena
            .text("readonly ")
            .append(element)
            .append(arena.text("[]"))
    }

    fn transpile_tuple_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        element_types: &[WriterType],
    ) -> Doc<'a> {
        arena
            .text("readonly [")
            .append(
                arena.intersperse(
                    element_types
                        .iter()
                        .map(|element| self.transpile_type(arena, element))
                        .collect::<Vec<_>>(),
                    arena.text(", "),
                ),
            )
            .append(arena.text("]"))
    }

    fn transpile_option_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        inner_type: &WriterType,
    ) -> Doc<'a> {
        self.needed_helpers.insert(NeededHelper::Option);
        arena
            .text("Option<")
            .append(self.transpile_type(arena, inner_type))
            .append(arena.text(">"))
    }

    fn transpile_record_type<'a>(&mut self, arena: &'a Arena<'a>, name: &str) -> Doc<'a> {
        arena.text(name.to_string())
    }

    fn transpile_enum_type<'a>(&mut self, arena: &'a Arena<'a>, name: &str) -> Doc<'a> {
        arena.text(name.to_string())
    }
}

#[cfg(test)]
impl TsTranspiler {
    pub(crate) fn page_literal(
        program: &WriterProgram,
        page: &WriterPageDeclaration,
        args: &HashMap<
            crate::symbols::attribute_name::AttributeName,
            crate::ir::runtime::value::Value<'_>,
        >,
    ) -> String {
        let mut transpiler = TsTranspiler::new();
        let fields: Vec<String> = page
            .parameters
            .iter()
            .map(|param| {
                format!(
                    "{}: {}",
                    param.name().as_str(),
                    transpiler.value_literal(program, &args[param.name()], &param.binder.typ)
                )
            })
            .collect();
        match fields.is_empty() {
            true => format!("{}()", page.name.as_str()),
            false => format!("{}({{ {} }})", page.name.as_str(), fields.join(", ")),
        }
    }

    fn value_literal(
        &mut self,
        program: &WriterProgram,
        value: &crate::ir::runtime::value::Value<'_>,
        typ: &WriterType,
    ) -> String {
        use crate::ir::runtime::value::Value;
        fn fields(
            transpiler: &mut TsTranspiler,
            program: &WriterProgram,
            tag: Option<&TypeName>,
            declared: &[crate::ir::writer_type::WriterField],
            fields: &[(FieldName, Value<'_>)],
        ) -> String {
            let mut parts: Vec<String> = tag
                .map(|tag| format!("_tag: {}", transpiler.quote_string(tag.as_str())))
                .into_iter()
                .collect();
            for (name, value) in fields {
                let typ = &declared
                    .iter()
                    .find(|field| field.name == *name)
                    .expect("a value has the fields of its type")
                    .typ;
                parts.push(format!(
                    "{}: {}",
                    name.as_str(),
                    transpiler.value_literal(program, value, typ)
                ));
            }
            format!("{{ {} }}", parts.join(", "))
        }
        match (value, typ) {
            (Value::String(string), WriterType::String) => self.quote_string(string),
            (Value::Bool(bool), WriterType::Bool) => bool.to_string(),
            (Value::Int(int), WriterType::Int) => int.to_string(),
            (Value::Float(float), WriterType::Float) if float.is_nan() => {
                "globalThis.NaN".to_string()
            }
            (Value::Float(float), WriterType::Float) if float.is_infinite() => match *float > 0.0 {
                true => "globalThis.Infinity".to_string(),
                false => "-globalThis.Infinity".to_string(),
            },
            (Value::Float(float), WriterType::Float) => format!("{float:?}"),
            (Value::Array(elements), WriterType::Array(element)) => {
                let elements: Vec<String> = elements
                    .iter()
                    .map(|value| self.value_literal(program, value, element))
                    .collect();
                format!("[{}]", elements.join(", "))
            }
            (Value::Option(None), WriterType::Option(_)) => "{ _tag: \"None\" }".to_string(),
            (Value::Option(Some(value)), WriterType::Option(inner)) => format!(
                "{{ _tag: \"Some\", value: {} }}",
                self.value_literal(program, value, inner)
            ),
            (Value::Tuple(values), WriterType::Tuple(types)) => {
                let elements: Vec<String> = values
                    .iter()
                    .zip(types)
                    .map(|(value, typ)| self.value_literal(program, value, typ))
                    .collect();
                format!("[{}]", elements.join(", "))
            }
            (Value::Record(values), WriterType::Record(name)) => {
                let record = program
                    .types
                    .record(name)
                    .expect("a record value has a declared type");
                fields(self, program, None, &record.fields, values)
            }
            (Value::Enum(variant, values), WriterType::Enum(name)) => {
                let declared = &program
                    .types
                    .enumeration(name)
                    .expect("an enum value has a declared type")
                    .variants
                    .iter()
                    .find(|declared| declared.name == *variant)
                    .expect("an enum value has a declared variant")
                    .fields;
                fields(self, program, Some(variant), declared, values)
            }
            (value, typ) => unreachable!("{value:?} is not a value of {typ:?}"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::hop::typing::{ComparableType, NumericType, Ty};
    use crate::ir::flat_program::FlatProgram;
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_to_writer;
    use crate::ir::flat_type::FlatType;
    use crate::ir::ir_page::IrPage;
    use crate::ir::optimize_flat;
    use crate::session::Session;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    fn check(source: &str, expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let (flat, pages) = session.compile_flat(None, None);
        let writer = flat_to_writer(flat, &pages, &HashMap::new());
        let output = TsTranspiler::new().transpile_program(&writer);
        expected.assert_eq(&output);
    }

    fn check_program(program: FlatProgram, expected: Expect) {
        let pages = IrPage::for_entrypoints(&program);
        let writer = flat_to_writer(optimize_flat(program), &pages, &HashMap::new());
        let output = TsTranspiler::new().transpile_program(&writer);
        expected.assert_eq(&output);
    }

    #[test]
    fn html_passed_to_a_recursive_function() {
        check(
            indoc! {r#"
                fn Nest(depth: Int, children: Html) -> Html {
                  match depth > 0 {
                    true => <div><Nest depth={depth - 1}>{children}</Nest></div>,
                    false => children,
                  }
                }

                page Test(name: String) {
                  fn body() -> Html {
                    <Nest depth={2}>
                      <b>{name}</b>
                    </Nest>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderNest_0(v_7: number, v_8: () => string): string {
                    let output: string = "";
                    const v_9: number = 0;
                    const v_10: boolean = v_9 < v_7;
                    if (v_10 as boolean) {
                        const v_11: number = 1;
                        const v_12: number = (v_7 - v_11) | 0;
                        output += "<div>";
                        output += renderNest_0(v_12, v_8);
                        output += "</div>";
                    } else {
                        output += v_8();
                    }
                    return output;
                }

                export function Test({name: v_0}: {name: string}): string {
                    let output: string = "";
                    const v_1: number = 2;
                    const v_18: () => string = (): string => {
                        let output: string = "";
                        output += "<b>";
                        output += escapeHtml(v_0);
                        output += "</b>";
                        return output;
                    };
                    output += renderNest_0(v_1, v_18);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn closure_that_a_recursive_function_writes_for_each_number() {
        check_program(
            FlatProgramBuilder::new()
                .function(
                    "Countdown",
                    [("n", Ty::Int), ("row", Ty::function([Ty::Int], Ty::Html))],
                    Ty::Html,
                    |t| {
                        t.match_(t.lte(ComparableType::Int, t.param("n"), t.int(0)), |m| {
                            m.arm(Pat::True, |t, _| t.html_concat([]));
                            m.arm(Pat::False, |t, _| {
                                let row = t.apply(t.param("row"), [t.param("n")]);
                                let rest = t.sub(NumericType::Int, t.param("n"), t.int(1));
                                let rest = t.call("Countdown", [rest, t.param("row")]);
                                t.html_concat([row, rest])
                            });
                        })
                    },
                )
                .entrypoint("Test", [("prefix", Ty::String)], |t| {
                    let prefix = t.param("prefix");
                    let row = t.lambda([FlatType::INT], |t, params| {
                        let text = t.string_concat([prefix, t.int_to_string(params[0])]);
                        t.element("li", [], Some(t.escape(text)))
                    });
                    t.element("ul", [], Some(t.call("Countdown", [t.int(3), row])))
                })
                .build()
                .unwrap(),
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderCountdown_0(v_0: number, v_1: (a0: number) => string): string {
                    let output: string = "";
                    const v_2: number = 0;
                    const v_3: boolean = v_0 <= v_2;
                    if (v_3 as boolean) {} else {
                        const v_6: number = 1;
                        const v_7: number = (v_0 - v_6) | 0;
                        output += v_1(v_0);
                        output += renderCountdown_0(v_7, v_1);
                    }
                    return output;
                }

                export function Test({prefix: v_11}: {prefix: string}): string {
                    let output: string = "";
                    const v_18: (a0: number) => string = (v_12: number): string => {
                        let output: string = "";
                        const v_13: string = v_12.toString();
                        output += "<li>";
                        output += escapeHtml(v_11);
                        output += escapeHtml(v_13);
                        output += "</li>";
                        return output;
                    };
                    const v_19: number = 3;
                    output += "<ul>";
                    output += renderCountdown_0(v_19, v_18);
                    output += "</ul>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn closure_that_matches_on_a_name_it_captures() {
        check_program(
            FlatProgramBuilder::new()
                .function(
                    "Sum",
                    [("n", Ty::Int), ("scale", Ty::function([Ty::Int], Ty::Int))],
                    Ty::Int,
                    |t| {
                        t.match_(t.lte(ComparableType::Int, t.param("n"), t.int(0)), |m| {
                            m.arm(Pat::True, |t, _| t.int(0));
                            m.arm(Pat::False, |t, _| {
                                let scaled = t.apply(t.param("scale"), [t.param("n")]);
                                let rest = t.sub(NumericType::Int, t.param("n"), t.int(1));
                                let rest = t.call("Sum", [rest, t.param("scale")]);
                                t.add(NumericType::Int, scaled, rest)
                            });
                        })
                    },
                )
                .entrypoint("Test", [("double", Ty::Bool)], |t| {
                    let scale = t.lambda([FlatType::INT], |t, params| {
                        t.match_(t.param("double"), |m| {
                            m.arm(Pat::True, |t, _| {
                                t.mul(NumericType::Int, params[0], t.int(2))
                            });
                            m.arm(Pat::False, |_, _| params[0]);
                        })
                    });
                    let sum = t.call("Sum", [t.int(3), scale]);
                    t.escape(t.int_to_string(sum))
                })
                .build()
                .unwrap(),
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderSum_0(v_0: number, v_1: (a0: number) => number): number {
                    const v_2: number = 0;
                    const v_3: boolean = v_0 <= v_2;
                    const v_23: number = (() => {
                        if (v_3 as boolean) {
                            const v_4: number = 0;
                            return v_4;
                        } else {
                            const v_5: number = v_1(v_0);
                            const v_6: number = 1;
                            const v_7: number = (v_0 - v_6) | 0;
                            const v_8: number = renderSum_0(v_7, v_1);
                            const v_9: number = (v_5 + v_8) | 0;
                            return v_9;
                        }
                    })();
                    return v_23;
                }

                export function Test({double: v_11}: {double: boolean}): string {
                    let output: string = "";
                    const v_17: (a0: number) => number = (v_12: number): number => {
                        const v_22: number = (() => {
                            if (v_11 as boolean) {
                                const v_13: number = 2;
                                const v_14: number = globalThis.Math.imul(v_12, v_13);
                                return v_14;
                            } else {
                                return v_12;
                            }
                        })();
                        return v_22;
                    };
                    const v_18: number = 3;
                    const v_19: number = renderSum_0(v_18, v_17);
                    const v_20: string = v_19.toString();
                    output += escapeHtml(v_20);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn closure_that_takes_html() {
        check_program(
            FlatProgramBuilder::new()
                .function(
                    "Wrap",
                    [("n", Ty::Int), ("wrap", Ty::function([Ty::Html], Ty::Html))],
                    Ty::Html,
                    |t| {
                        t.match_(t.lte(ComparableType::Int, t.param("n"), t.int(0)), |m| {
                            m.arm(Pat::True, |t, _| t.text("x"));
                            m.arm(Pat::False, |t, _| {
                                let rest = t.sub(NumericType::Int, t.param("n"), t.int(1));
                                let inner = t.call("Wrap", [rest, t.param("wrap")]);
                                t.apply(t.param("wrap"), [inner])
                            });
                        })
                    },
                )
                .entrypoint("Test", [], |t| {
                    let wrap = t.lambda([FlatType::HTML], |t, params| {
                        t.element("b", [], Some(params[0]))
                    });
                    t.call("Wrap", [t.int(2), wrap])
                })
                .build()
                .unwrap(),
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function renderWrap_0(v_0: number, v_1: (a0: () => string) => string): string {
                    let output: string = "";
                    const v_2: number = 0;
                    const v_3: boolean = v_0 <= v_2;
                    if (v_3 as boolean) {
                        output += "x";
                    } else {
                        const v_5: number = 1;
                        const v_6: number = (v_0 - v_5) | 0;
                        const v_15: () => string = (): string => {
                            let output: string = "";
                            output += renderWrap_0(v_6, v_1);
                            return output;
                        };
                        output += v_1(v_15);
                    }
                    return output;
                }

                export function Test(): string {
                    let output: string = "";
                    const v_12: (a0: () => string) => string = (v_10: () => string): string => {
                        let output: string = "";
                        output += "<b>";
                        output += v_10();
                        output += "</b>";
                        return output;
                    };
                    const v_13: number = 2;
                    output += renderWrap_0(v_13, v_12);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn closure_that_renders_html_bound_in_a_block_that_produces_a_value() {
        check_program(
            FlatProgramBuilder::new()
                .function(
                    "Count",
                    [("n", Ty::Int), ("row", Ty::function([Ty::Int], Ty::Html))],
                    Ty::Int,
                    |t| {
                        t.match_(t.lte(ComparableType::Int, t.param("n"), t.int(0)), |m| {
                            m.arm(Pat::True, |t, _| t.int(0));
                            m.arm(Pat::False, |t, _| {
                                let rest = t.sub(NumericType::Int, t.param("n"), t.int(1));
                                let rest = t.call("Count", [rest, t.param("row")]);
                                t.add(NumericType::Int, t.int(1), rest)
                            });
                        })
                    },
                )
                .entrypoint("Test", [("show", Ty::Bool)], |t| {
                    let count = t.match_(t.param("show"), |m| {
                        m.arm(Pat::True, |t, _| {
                            let row = t.lambda([FlatType::INT], |t, params| {
                                t.escape(t.int_to_string(params[0]))
                            });
                            t.call("Count", [t.int(3), row])
                        });
                        m.arm(Pat::False, |t, _| t.int(0));
                    });
                    t.escape(t.int_to_string(count))
                })
                .build()
                .unwrap(),
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderCount_0(v_0: number, v_1: (a0: number) => string): number {
                    const v_2: number = 0;
                    const v_3: boolean = v_0 <= v_2;
                    const v_23: number = (() => {
                        if (v_3 as boolean) {
                            const v_4: number = 0;
                            return v_4;
                        } else {
                            const v_5: number = 1;
                            const v_6: number = (v_0 - v_5) | 0;
                            const v_7: number = renderCount_0(v_6, v_1);
                            const v_8: number = 1;
                            const v_9: number = (v_8 + v_7) | 0;
                            return v_9;
                        }
                    })();
                    return v_23;
                }

                export function Test({show: v_11}: {show: boolean}): string {
                    let output: string = "";
                    const v_22: number = (() => {
                        if (v_11 as boolean) {
                            const v_15: (a0: number) => string = (v_12: number): string => {
                                let output: string = "";
                                const v_13: string = v_12.toString();
                                output += escapeHtml(v_13);
                                return output;
                            };
                            const v_16: number = 3;
                            const v_17: number = renderCount_0(v_16, v_15);
                            return v_17;
                        } else {
                            const v_18: number = 0;
                            return v_18;
                        }
                    })();
                    const v_20: string = v_22.toString();
                    output += escapeHtml(v_20);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn simple_page() {
        check(
            indoc! {r#"
                page HelloWorld() {
                  fn body() -> Html {
                    <h1>Hello, World!</h1>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export function HelloWorld(): string {
                    let output: string = "";
                    output += "<h1>Hello, World!</h1>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn page_with_empty_tuple() {
        check(
            indoc! {r#"
                record Holder {
                  nothing: Tuple[],
                }

                page Test(unit: Tuple[]) {
                  fn body() -> Html {
                    let held = Holder {nothing: ()};
                    <>{[unit, held.nothing].len().to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Holder = {
                    readonly nothing: readonly [],
                };

                export function Test({unit: v_0}: {unit: readonly []}): string {
                    let output: string = "";
                    const v_1: readonly [] = [];
                    const v_2: Holder = {nothing: v_1};
                    const v_3: readonly [] = v_2.nothing;
                    const v_4: readonly (readonly [])[] = [v_0, v_3];
                    const v_5: number = v_4.length;
                    const v_6: string = v_5.toString();
                    output += escapeHtml(v_6);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn page_with_params_and_escaping() {
        check(
            indoc! {r#"
                page UserInfo(name: String, age: String) {
                  fn body() -> Html {
                    <div>
                      <h2>Name: {name}</h2>
                      <p>Age: {age}</p>
                    </div>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function UserInfo({
                    name: v_0,
                    age: v_1
                }: {
                    name: string,
                    age: string
                }): string {
                    let output: string = "";
                    output += "<div><h2>Name: ";
                    output += escapeHtml(v_0);
                    output += "</h2><p>Age: ";
                    output += escapeHtml(v_1);
                    output += "</p></div>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn conditional_display() {
        check(
            indoc! {r#"
                page ConditionalDisplay(title: String, show: Bool) {
                  fn body() -> Html {
                    match show {
                      true => <h1>{title}</h1>,
                      false => <></>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function ConditionalDisplay({
                    title: v_0,
                    show: v_1
                }: {
                    title: string,
                    show: boolean
                }): string {
                    let output: string = "";
                    if (v_1 as boolean) {
                        output += "<h1>";
                        output += escapeHtml(v_0);
                        output += "</h1>";
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn for_loop_with_array() {
        check(
            indoc! {r#"
                page ListItems(items: Array[String]) {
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
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function ListItems({items: v_0}: {items: readonly string[]}): string {
                    let output: string = "";
                    output += "<ul>";
                    for (const v_1 of v_0) {
                        output += "<li>";
                        output += escapeHtml(v_1);
                        output += "</li>";
                    }
                    output += "</ul>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn arrays_of_arrays_tuples_and_closures() {
        check(
            indoc! {r#"
                fn adder(n: Int) -> Fn[Int, Int] {
                  |m| n + m
                }

                page Test(grid: Array[Array[Int]], pairs: Array[Tuple[Int, String]]) {
                  fn body() -> Html {
                    let adders = [adder(1), adder(2)];
                    <>
                      {for row in grid {
                        {for n in row {
                          <>{n.to_string()}</>
                        }}
                      }}
                      {pairs.len().to_string()}
                      {adders.len().to_string()}
                    </>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderAdder_0(v_21: number): (a0: number) => number {
                    const v_25: (a0: number) => number = (v_22: number): number => {
                        const v_23: number = (v_21 + v_22) | 0;
                        return v_23;
                    };
                    return v_25;
                }

                export function Test({
                    grid: v_0,
                    pairs: v_1
                }: {
                    grid: readonly (readonly number[])[],
                    pairs: readonly (readonly [number, string])[]
                }): string {
                    let output: string = "";
                    const v_2: number = 1;
                    const v_3: (a0: number) => number = renderAdder_0(v_2);
                    const v_4: number = 2;
                    const v_5: (a0: number) => number = renderAdder_0(v_4);
                    const v_6: readonly ((a0: number) => number)[] = [v_3, v_5];
                    const v_14: number = v_1.length;
                    const v_15: string = v_14.toString();
                    const v_17: number = v_6.length;
                    const v_18: string = v_17.toString();
                    for (const v_7 of v_0) {
                        for (const v_8 of v_7) {
                            const v_9: string = v_8.toString();
                            output += escapeHtml(v_9);
                        }
                    }
                    output += escapeHtml(v_15);
                    output += escapeHtml(v_18);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn for_loop_with_range() {
        check(
            indoc! {r#"
                page Counter() {
                  fn body() -> Html {
                    for i in 1..=3 {
                      <>{i.to_string()},</>
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function Counter(): string {
                    let output: string = "";
                    const v_0: number = 1;
                    const v_1: number = 3;
                    const v_2: readonly number[] = globalThis.Array.from({ length: v_1 - v_0 + 1 }, (_, index) => v_0 + index);
                    for (const v_3 of v_2) {
                        const v_4: string = v_3.toString();
                        output += escapeHtml(v_4);
                        output += ",";
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn record_declarations() {
        check(
            indoc! {r#"
                record User {
                  name: String,
                  age: Int,
                  active: Bool,
                }

                record Address {
                  street: String,
                  city: String,
                }

                page UserProfile(user: User, address: Address) {
                  fn body() -> Html {
                    <div>{user.name}{address.city}</div>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Address = {
                    readonly street: string,
                    readonly city: string,
                };

                export type User = {
                    readonly name: string,
                    readonly age: number,
                    readonly active: boolean,
                };

                export function UserProfile({
                    user: v_0,
                    address: v_1
                }: {
                    user: User,
                    address: Address
                }): string {
                    let output: string = "";
                    const v_2: string = v_0.name;
                    const v_4: string = v_1.city;
                    output += "<div>";
                    output += escapeHtml(v_2);
                    output += escapeHtml(v_4);
                    output += "</div>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn record_literal() {
        check(
            indoc! {r#"
                record User {
                  name: String,
                  age: Int,
                }

                page CreateUser() {
                  fn body() -> Html {
                    let user = User {name: "John", age: 30};
                    <div>{user.name}</div>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type User = {
                    readonly name: string,
                    readonly age: number,
                };

                export function CreateUser(): string {
                    let output: string = "";
                    const v_0: string = "John";
                    const v_1: number = 30;
                    const v_2: User = {name: v_0, age: v_1};
                    const v_3: string = v_2.name;
                    output += "<div>";
                    output += escapeHtml(v_3);
                    output += "</div>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn recursive_record_declaration() {
        check(
            indoc! {r#"
                record Node {
                  value: Int,
                  next: Option[Node],
                }

                page Test(node: Node) {
                  fn body() -> Html {
                    <>{node.value.to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Node = {
                    readonly value: number,
                    readonly next: Option<Node>,
                };

                export function Test({node: v_0}: {node: Node}): string {
                    let output: string = "";
                    const v_1: number = v_0.value;
                    const v_2: string = v_1.toString();
                    output += escapeHtml(v_2);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn recursive_enum_declaration() {
        check(
            indoc! {r#"
                enum IntList {
                  Cons {
                    head: Int,
                    tail: IntList,
                  },
                  Nil,
                }

                page Test(list: IntList) {
                  fn body() -> Html {
                    match list {
                      IntList::Cons {head: _, tail: _} => <>hello</>,
                      IntList::Nil => <>hello</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type IntList =
                    | { readonly _tag: "Cons", readonly head: number, readonly tail: IntList }
                    | { readonly _tag: "Nil" };

                export function Test({list: v_0}: {list: IntList}): string {
                    let output: string = "";
                    const s_0: IntList = v_0;
                    switch (s_0._tag) {
                        case "Cons": {
                            output += "hello";
                            break;
                        }
                        case "Nil": {
                            output += "hello";
                            break;
                        }
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn enum_and_empty_record_literals() {
        check(
            indoc! {r#"
                record Marker {}

                enum Shape {
                  Circle {radius: Int},
                  Point,
                }

                page Test(items: Array[Shape]) {
                  fn body() -> Html {
                    let marker = Marker {};
                    let shapes = [Shape::Circle {radius: 1}, Shape::Point];
                    let first = shapes.get(0);
                    <>
                      {match Shape::Point {
                        Shape::Circle {radius: _} => <>circle</>,
                        Shape::Point => <>point</>,
                      }}
                      {match first {
                        Some(_) => <>some</>,
                        None => <>none</>,
                      }}
                      {[marker].len().to_string()}
                      {items.len().to_string()}
                    </>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Shape =
                    | { readonly _tag: "Circle", readonly radius: number }
                    | { readonly _tag: "Point" };

                export type Marker = { readonly [key: string]: never };

                export function Test({items: v_0}: {items: readonly Shape[]}): string {
                    let output: string = "";
                    const v_1: Marker = {};
                    const v_2: number = 1;
                    const v_3: Shape = {_tag: "Circle", radius: v_2} as Shape;
                    const v_4: Shape = {_tag: "Point"} as Shape;
                    const v_5: readonly Shape[] = [v_3, v_4];
                    const v_6: number = 0;
                    const v_7: Option<Shape> = 0 <= v_6 && v_6 < v_5.length ? {_tag: "Some", value: v_5[v_6]!} as Option<Shape> : {_tag: "None"} as Option<Shape>;
                    const v_8: Shape = {_tag: "Point"} as Shape;
                    const v_19: readonly Marker[] = [v_1];
                    const v_20: number = v_19.length;
                    const v_21: string = v_20.toString();
                    const v_23: number = v_0.length;
                    const v_24: string = v_23.toString();
                    const s_0: Shape = v_8;
                    switch (s_0._tag) {
                        case "Circle": {
                            output += "circle";
                            break;
                        }
                        case "Point": {
                            output += "point";
                            break;
                        }
                    }
                    const s_1: Option<Shape> = v_7;
                    switch (s_1._tag) {
                        case "Some": {
                            output += "some";
                            break;
                        }
                        case "None": {
                            output += "none";
                            break;
                        }
                    }
                    output += escapeHtml(v_21);
                    output += escapeHtml(v_24);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn recursive_record_literal() {
        check(
            indoc! {r#"
                record Node {
                  value: Int,
                  next: Option[Node],
                }

                page Test() {
                  fn body() -> Html {
                    let node = Node {value: 2, next: Some(Node {value: 1, next: None})};
                    <>{node.value.to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Node = {
                    readonly value: number,
                    readonly next: Option<Node>,
                };

                export function Test(): string {
                    let output: string = "";
                    const v_0: number = 2;
                    const v_1: number = 1;
                    const v_2: Option<Node> = {_tag: "None"} as Option<Node>;
                    const v_3: Node = {value: v_1, next: v_2};
                    const v_4: Option<Node> = {_tag: "Some", value: v_3} as Option<Node>;
                    const v_5: Node = {value: v_0, next: v_4};
                    const v_6: number = v_5.value;
                    const v_7: string = v_6.toString();
                    output += escapeHtml(v_7);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn enum_without_variants() {
        check(
            indoc! {r#"
                enum Color {}

                page Test(color: Option[Color]) {
                  fn body() -> Html {
                    match color {
                      Some(_) => <>hi</>,
                      None => <>hi</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                export type Color = never;

                export function Test({color: v_0}: {color: Option<Color>}): string {
                    let output: string = "";
                    const s_0: Option<Color> = v_0;
                    switch (s_0._tag) {
                        case "Some": {
                            output += "hi";
                            break;
                        }
                        case "None": {
                            output += "hi";
                            break;
                        }
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn match_expression() {
        check(
            indoc! {r#"
                enum Color {
                  Red,
                  Green,
                  Blue,
                }

                page ColorName(color: Color) {
                  fn body() -> Html {
                    <>{match color {
                      Color::Red => "red",
                      Color::Green => "green",
                      Color::Blue => "blue",
                    }}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Color =
                    | { readonly _tag: "Red" }
                    | { readonly _tag: "Green" }
                    | { readonly _tag: "Blue" };

                export function ColorName({color: v_0}: {color: Color}): string {
                    let output: string = "";
                    const v_7: string = (() => {
                        const s_0: Color = v_0;
                        switch (s_0._tag) {
                            case "Red": {
                                const v_1: string = "red";
                                return v_1;
                            }
                            case "Green": {
                                const v_2: string = "green";
                                return v_2;
                            }
                            case "Blue": {
                                const v_3: string = "blue";
                                return v_3;
                            }
                        }
                    })();
                    output += escapeHtml(v_7);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn bool_match_expression() {
        check(
            indoc! {r#"
                page IsActive(active: Bool) {
                  fn body() -> Html {
                    <>{match active {true => "yes", false => "no"}}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function IsActive({active: v_0}: {active: boolean}): string {
                    let output: string = "";
                    const v_6: string = (() => {
                        if (v_0 as boolean) {
                            const v_1: string = "yes";
                            return v_1;
                        } else {
                            const v_2: string = "no";
                            return v_2;
                        }
                    })();
                    output += escapeHtml(v_6);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn option_match_expression() {
        check(
            indoc! {r#"
                page CheckOption(opt: Option[Int]) {
                  fn body() -> Html {
                    <>{match opt {Some(_) => "has value", None => "empty"}}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function CheckOption({opt: v_0}: {opt: Option<number>}): string {
                    let output: string = "";
                    const v_6: string = (() => {
                        const s_0: Option<number> = v_0;
                        switch (s_0._tag) {
                            case "Some": {
                                const v_1: string = "has value";
                                return v_1;
                            }
                            case "None": {
                                const v_2: string = "empty";
                                return v_2;
                            }
                        }
                    })();
                    output += escapeHtml(v_6);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn nested_option_match_expression() {
        check(
            indoc! {r#"
                page CheckNestedOption(opt: Option[Option[Bool]]) {
                  fn body() -> Html {
                    <>{match opt {
                      Some(Some(true)) => "some-some-true",
                      Some(Some(false)) => "some-some-false",
                      Some(None) => "some-none",
                      None => "none",
                    }}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function CheckNestedOption({
                    opt: v_0
                }: {
                    opt: Option<Option<boolean>>
                }): string {
                    let output: string = "";
                    const v_12: string = (() => {
                        const s_0: Option<Option<boolean>> = v_0;
                        switch (s_0._tag) {
                            case "Some": {
                                const v_8 = s_0.value;
                                const v_11: string = (() => {
                                    const s_1: Option<boolean> = v_8;
                                    switch (s_1._tag) {
                                        case "Some": {
                                            const v_9 = s_1.value;
                                            const v_10: string = (() => {
                                                if (v_9 as boolean) {
                                                    const v_1: string = "some-some-true";
                                                    return v_1;
                                                } else {
                                                    const v_2: string = "some-some-false";
                                                    return v_2;
                                                }
                                            })();
                                            return v_10;
                                        }
                                        case "None": {
                                            const v_3: string = "some-none";
                                            return v_3;
                                        }
                                    }
                                })();
                                return v_11;
                            }
                            case "None": {
                                const v_4: string = "none";
                                return v_4;
                            }
                        }
                    })();
                    output += escapeHtml(v_12);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn option_match_statement() {
        check(
            indoc! {r#"
                page DisplayOption(opt: Option[String]) {
                  fn body() -> Html {
                    match opt {
                      Some(value) => <span>Found: {value}</span>,
                      None => <span>Nothing</span>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function DisplayOption({opt: v_0}: {opt: Option<string>}): string {
                    let output: string = "";
                    const s_0: Option<string> = v_0;
                    switch (s_0._tag) {
                        case "Some": {
                            const v_10 = s_0.value;
                            output += "<span>Found: ";
                            output += escapeHtml(v_10);
                            output += "</span>";
                            break;
                        }
                        case "None": {
                            output += "<span>Nothing</span>";
                            break;
                        }
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn option_literal() {
        check(
            indoc! {r#"
                page TestOptionLiteral() {
                  fn body() -> Html {
                    let opt1: Option[String] = Some("hello");
                    let opt2: Option[String] = None;
                    <>
                      {match opt1 {Some(_) => "has value", None => "empty"}}
                      {match opt2 {Some(_) => "HAS", None => "EMPTY"}}
                    </>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function TestOptionLiteral(): string {
                    let output: string = "";
                    const v_0: string = "hello";
                    const v_1: Option<string> = {_tag: "Some", value: v_0} as Option<string>;
                    const v_2: Option<string> = {_tag: "None"} as Option<string>;
                    const v_12: string = (() => {
                        const s_0: Option<string> = v_1;
                        switch (s_0._tag) {
                            case "Some": {
                                const v_3: string = "has value";
                                return v_3;
                            }
                            case "None": {
                                const v_4: string = "empty";
                                return v_4;
                            }
                        }
                    })();
                    const v_13: string = (() => {
                        const s_1: Option<string> = v_2;
                        switch (s_1._tag) {
                            case "Some": {
                                const v_7: string = "HAS";
                                return v_7;
                            }
                            case "None": {
                                const v_8: string = "EMPTY";
                                return v_8;
                            }
                        }
                    })();
                    output += escapeHtml(v_12);
                    output += escapeHtml(v_13);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn option_literal_inline_match_stmt() {
        check(
            indoc! {r#"
                page TestInlineMatch() {
                  fn body() -> Html {
                    let opt = Some("world");
                    match opt {
                      Some(v) => <>Got:{v}</>,
                      None => <>Empty</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function TestInlineMatch(): string {
                    let output: string = "";
                    const v_0: string = "world";
                    const v_1: Option<string> = {_tag: "Some", value: v_0} as Option<string>;
                    const s_0: Option<string> = v_1;
                    switch (s_0._tag) {
                        case "Some": {
                            const v_9 = s_0.value;
                            output += "Got:";
                            output += escapeHtml(v_9);
                            break;
                        }
                        case "None": {
                            output += "Empty";
                            break;
                        }
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn option_match_statement_on_expression_subject() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    match Some("x") {
                      Some(value) => {
                        match Some(value) {
                          Some(inner) => <>{inner}</>,
                          None => <>none2</>,
                        }
                      },
                      None => <>none1</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                export type Option<T> =
                    | { readonly _tag: "Some", readonly value: T }
                    | { readonly _tag: "None" };

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function Test(): string {
                    let output: string = "";
                    const v_0: string = "x";
                    const v_1: Option<string> = {_tag: "Some", value: v_0} as Option<string>;
                    const s_0: Option<string> = v_1;
                    switch (s_0._tag) {
                        case "Some": {
                            const v_13 = s_0.value;
                            const v_3: Option<string> = {_tag: "Some", value: v_13} as Option<string>;
                            const s_1: Option<string> = v_3;
                            switch (s_1._tag) {
                                case "Some": {
                                    const v_14 = s_1.value;
                                    output += escapeHtml(v_14);
                                    break;
                                }
                                case "None": {
                                    output += "none2";
                                    break;
                                }
                            }
                            break;
                        }
                        case "None": {
                            output += "none1";
                            break;
                        }
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn bool_match_expression_on_expression_subject() {
        check(
            indoc! {r#"
                page IsActive(active: Bool) {
                  fn body() -> Html {
                    <>{match !active {true => "yes", false => "no"}}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export function IsActive({active: v_0}: {active: boolean}): string {
                    let output: string = "";
                    const v_1: boolean = !v_0;
                    const v_7: string = (() => {
                        if (v_1 as boolean) {
                            const v_2: string = "yes";
                            return v_2;
                        } else {
                            const v_3: string = "no";
                            return v_3;
                        }
                    })();
                    output += escapeHtml(v_7);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn enum_with_fields() {
        check(
            indoc! {r#"
                enum Outcome {
                  Success {
                    value: Int,
                  },
                  Failure {
                    message: String,
                  },
                }

                page ShowOutcome() {
                  fn body() -> Html {
                    let ok = Outcome::Success {value: 42};
                    <div>
                      {match ok {
                        Outcome::Success {value: v} => v.to_string(),
                        Outcome::Failure {message: m} => m,
                      }}
                    </div>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Outcome =
                    | { readonly _tag: "Success", readonly value: number }
                    | { readonly _tag: "Failure", readonly message: string };

                export function ShowOutcome(): string {
                    let output: string = "";
                    const v_0: number = 42;
                    const v_1: Outcome = {_tag: "Success", value: v_0} as Outcome;
                    const v_11: string = (() => {
                        const s_0: Outcome = v_1;
                        switch (s_0._tag) {
                            case "Success": {
                                const { value: v_9 } = s_0;
                                const v_3: string = v_9.toString();
                                return v_3;
                            }
                            case "Failure": {
                                const { message: v_10 } = s_0;
                                return v_10;
                            }
                        }
                    })();
                    output += "<div>";
                    output += escapeHtml(v_11);
                    output += "</div>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn enum_match_with_field_bindings() {
        check(
            indoc! {r#"
                enum Outcome {
                  Success {
                    value: String,
                  },
                  Failure {
                    message: String,
                  },
                }

                page ShowOutcome(r: Outcome) {
                  fn body() -> Html {
                    match r {
                      Outcome::Success {value: v} => <>Value: {v}</>,
                      Outcome::Failure {message: m} => <>Error: {m}</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                export type Outcome =
                    | { readonly _tag: "Success", readonly value: string }
                    | { readonly _tag: "Failure", readonly message: string };

                export function ShowOutcome({r: v_0}: {r: Outcome}): string {
                    let output: string = "";
                    const s_0: Outcome = v_0;
                    switch (s_0._tag) {
                        case "Success": {
                            const { value: v_10 } = s_0;
                            output += "Value: ";
                            output += escapeHtml(v_10);
                            break;
                        }
                        case "Failure": {
                            const { message: v_11 } = s_0;
                            output += "Error: ";
                            output += escapeHtml(v_11);
                            break;
                        }
                    }
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn fragment_returning_function_called_in_value_position() {
        check(
            indoc! {r#"
                fn Frag() -> Html {
                  <b>hi</b>
                }

                page Test() {
                  fn body() -> Html {
                    let x = Frag();
                    <>{x}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function renderFrag_0(): string {
                    let output: string = "";
                    output += "<b>hi</b>";
                    return output;
                }

                export function Test(): string {
                    let output: string = "";
                    output += renderFrag_0();
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn snake_case_function_name_mangling() {
        check(
            indoc! {r#"
                fn format_price(price: Int) -> Int {
                  price
                }

                page Test() {
                  fn body() -> Html {
                    <>{format_price(price: 5).to_string()}</>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderFormatPrice_0(v_5: number): number {
                    return v_5;
                }

                export function Test(): string {
                    let output: string = "";
                    const v_0: number = 5;
                    const v_1: number = renderFormatPrice_0(v_0);
                    const v_2: string = v_1.toString();
                    output += escapeHtml(v_2);
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn function_called_in_range_bound_and_interpolation() {
        check(
            indoc! {r#"
                fn foo(x: Int) -> Int {
                  x + 10
                }

                page Test() {
                  fn body() -> Html {
                    <div>
                      {for x in 0..=foo(x: -7) {
                        <>{x.to_string()},</>
                      }}
                      {foo(x: 10).to_string()}
                    </div>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderFoo_0(v_16: number): number {
                    const v_17: number = 10;
                    const v_18: number = (v_16 + v_17) | 0;
                    return v_18;
                }

                export function Test(): string {
                    let output: string = "";
                    const v_0: number = 0;
                    const v_1: number = -7;
                    const v_2: number = renderFoo_0(v_1);
                    const v_3: readonly number[] = globalThis.Array.from({ length: v_2 - v_0 + 1 }, (_, index) => v_0 + index);
                    const v_10: number = 10;
                    const v_11: number = renderFoo_0(v_10);
                    const v_12: string = v_11.toString();
                    output += "<div>";
                    for (const v_4 of v_3) {
                        const v_5: string = v_4.toString();
                        output += escapeHtml(v_5);
                        output += ",";
                    }
                    output += escapeHtml(v_12);
                    output += "</div>";
                    return output;
                }
            "#]],
        );
    }

    #[test]
    fn passes_a_parameter_whose_name_is_not_an_identifier_by_position() {
        check(
            indoc! {r#"
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest></button>
                }

                page Test() {
                  fn body() -> Html {
                    <Button data-x="1"/>
                  }
                }
            "#},
            expect![[r#"
                // This file is generated by the hop compiler.
                // It is not intended for manual editing.

                function escapeHtml(str: string): string {
                    return str
                        .replace(/&/g, '&amp;')
                        .replace(/</g, '&lt;')
                        .replace(/>/g, '&gt;')
                        .replace(/"/g, '&quot;')
                        .replace(/\r/g, '&#13;');
                }

                function renderButton_0(v_2: string): string {
                    let output: string = "";
                    output += "<button data-x=\"";
                    output += escapeHtml(v_2);
                    output += "\"></button>";
                    return output;
                }

                export function Test(): string {
                    let output: string = "";
                    const v_0: string = "1";
                    output += renderButton_0(v_0);
                    return output;
                }
            "#]],
        );
    }
}
