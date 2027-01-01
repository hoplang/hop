use std::collections::{HashMap, HashSet};

use crate::document::CheapString;
use crate::hop::typing::{
    CaseVar, Decision, FieldBinding, Pattern, Variable, compile_decision_tree,
};
use crate::html::write_escaped_html;
use crate::ir::document_shell::DocumentShell;
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::{
    FlatArrayFold, FlatArrayLoop, FlatBinding, FlatBlock, FlatEntrypoint, FlatFor, FlatFunction,
    FlatLambda, FlatMatch, FlatMatchArm, FlatOp, FlatOptionMap, FlatPattern, FlatProgram,
    OptionMapKind,
};
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};
use crate::ir::flat_type_declarations::{FlatField, FlatTypeDeclarations};
use crate::ir::function_id::{FunctionId, FunctionIdCounter};
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::ir_function::IrFunction;
use crate::ir::ir_lambda::IrLambda;
use crate::ir::ir_page::IrPage;
use crate::ir::ir_parameter::IrParameter;
use crate::ir::marker_kind::MarkerKind;
use crate::ir::value_id::{ValueId, ValueIdCounter};
use crate::ir::writer_program::{
    WriterArrayFold, WriterArrayLoop, WriterBlock, WriterFor, WriterFunctionBody,
    WriterFunctionDeclaration, WriterOp, WriterPageDeclaration, WriterProgram, WriterStmt,
};
use crate::ir::writer_switch::{WriterEnumMatchArm, WriterEnumPattern, WriterSwitch};
use crate::ir::writer_type::{
    WriterEnum, WriterField, WriterRecord, WriterResult, WriterSignature, WriterType,
    WriterTypeDeclarations, WriterVariant,
};
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;

/// Lower a Flat program to the Writer.
///
/// Values stay lets, in their order. Html is written where it is read, as a
/// part of a concat, the children of an element, the result of a block or
/// the argument of a call for an Html parameter. Html is read at most once
/// on each path and never from a loop body it is bound outside of, so Html
/// read once in each arm of a match is written in each, and Html that
/// nothing reads is not written at all. An Html parameter takes a closure
/// without parameters that writes the Html, and the function applies it
/// where it reads the parameter, which it does at most once on each path
/// and never in a loop, so the Html is never held. The Html a call passes
/// for an Html parameter becomes such a closure, except Html that only
/// applies one, which passes that closure on. A string constant or concat
/// that only escapes and attribute values read is escaped now, part by
/// part.
///
/// Html is never part of another type, and only what gives Html takes it,
/// so what computes a value reads no Html.
///
/// A click never happens on a page rendered to a string, so the clicks are
/// left out.
///
/// A closure is a lambda, a parameter, or the result of a call, an
/// application or a match. It may outlive the function or closure
/// that made it, so a backend keeps what a closure captures alive as long
/// as the closure. A lambda becomes a let at the start of its block, with
/// the body a function that writes or returns would have. Its Html
/// parameters take closures, as those of a function do.
///
/// A match compiles to a decision tree. A switch of the tree becomes a
/// Writer switch on the part of the subject it tests, a record or tuple the
/// tree takes apart becomes field accesses and tuple indexes, and a leaf
/// becomes the arm it selects, reading the parts its pattern binds. A record
/// or tuple the program constructs is taken apart by reading the operands of
/// its constructor, which is not bound at all when only matches read it and
/// none of their arms binds it as a whole.
///
/// An arm that several leaves select is lowered once for each of them, and
/// Html written in several arms is lowered once for each. Every copy after
/// the first binds fresh names, so that the program binds every name once.
///
/// The Flat IR has no pages, so the pages come beside the program, each
/// pointing at the entrypoints that render it. Their bodies are written into
/// the page. With a shell, a page writes a whole document, the
/// shell around its head and its body. Without one, a page writes its head
/// and its body alone.
pub fn flat_to_writer(
    program: FlatProgram,
    pages: &[IrPage],
    shells: &HashMap<TypeName, DocumentShell>,
) -> WriterProgram {
    let FlatProgram {
        types,
        functions,
        lambdas,
        entrypoints,
        value_ids,
        function_ids,
    } = program;
    let callees = functions
        .iter()
        .map(|function| (function.function.id, function.function.clone()))
        .collect();
    let island_parameters = functions
        .iter()
        .map(|function| {
            let parameters = function
                .parameters
                .iter()
                .filter_map(|parameter| match &parameter.binder.typ {
                    FlatType::Data(typ) => Some(typ.clone()),
                    FlatType::Html => None,
                })
                .collect();
            (function.function.id, parameters)
        })
        .collect();
    let mut lowerer = Lowerer {
        types: &types,
        lambdas: &lambdas,
        callees,
        island_parameters,
        function_ids,
        encoding_functions: Vec::new(),
        value_ids,
        bindings: HashMap::new(),
        html: HashMap::new(),
        html_parameters: HashSet::new(),
        binder_types: HashMap::new(),
        readers: HashMap::new(),
        aliases: HashMap::new(),
        bound: HashSet::new(),
    };
    let functions: Vec<FlatFunction> = functions
        .into_iter()
        .filter(|function| !matches!(function.modifier, IrModifier::Mut | IrModifier::Test))
        .collect();
    for function in &functions {
        for param in &function.parameters {
            lowerer.analyze_parameter(&param.binder);
        }
        lowerer.analyze_block(&function.body);
    }
    for lambda in &lambdas {
        if lambda.modifier == IrModifier::Mut {
            continue;
        }
        for capture in &lambda.captures {
            if let FlatType::Data(typ) = &capture.typ {
                lowerer.binder_types.insert(capture.var, typ.clone());
            }
        }
        for param in &lambda.parameters {
            lowerer.analyze_parameter(param);
        }
        lowerer.analyze_block(&lambda.body);
    }
    for entrypoint in &entrypoints {
        for param in &entrypoint.parameters {
            lowerer.analyze_parameter(&param.widen().binder);
        }
        lowerer.analyze_block(&entrypoint.body);
    }
    let mut page_entrypoints: HashMap<EntrypointId, _> = entrypoints
        .iter()
        .enumerate()
        .map(|(index, entrypoint)| (EntrypointId::new(index), entrypoint))
        .collect();
    let pages = pages
        .iter()
        .map(|page| {
            let mut take = |id: &EntrypointId| {
                page_entrypoints
                    .remove(id)
                    .expect("each page points at entrypoints of its own")
            };
            let head = page.head.as_ref().map(&mut take);
            let body = take(&page.body);
            lowerer.lower_page(page.name.clone(), head, body, shells.get(&page.name))
        })
        .collect();
    let mut functions: Vec<WriterFunctionDeclaration> = functions
        .iter()
        .map(|decl| lowerer.lower_function(decl))
        .collect();
    let mut declared = 0;
    while let Some((name, function)) = lowerer.encoding_functions.get(declared).cloned() {
        declared += 1;
        functions.push(lowerer.encoding_function_declaration(&name, function));
    }
    WriterProgram {
        types: type_declarations(&types),
        pages,
        functions,
    }
}

/// The longest a constant write grows by merging with the write before it,
/// which keeps the string literals in generated code short.
const WRITE_LIMIT: usize = 60;

/// Append a constant write, merged into the write before it while the
/// combined length stays below the limit.
fn write(out: &mut Vec<WriterStmt>, content: &str) {
    if let Some(WriterStmt::Write(previous)) = out.last_mut() {
        if previous.len() + content.len() < WRITE_LIMIT {
            previous.push_str(content);
            return;
        }
    }
    out.push(WriterStmt::Write(content.to_string()));
}

/// The Writer type of a parameter, where Html is a closure without
/// parameters that writes it, in the signatures of closures as well, and a
/// closure that mutates is the unit tuple.
fn parameter_type(typ: &FlatType) -> WriterType {
    match typ {
        FlatType::Html => WriterType::Function(WriterSignature {
            parameters: Vec::new(),
            result: WriterResult::Writes,
        }),
        FlatType::Data(data) => data_type(data),
    }
}

fn writes_html(typ: &FlatType) -> bool {
    matches!(typ, FlatType::Data(FlatDataType::Function(signature))
        if *signature.result == FlatType::HTML)
}

fn is_mut_closure(typ: &FlatType) -> bool {
    matches!(typ, FlatType::Data(FlatDataType::Function(signature))
        if signature.modifier == IrModifier::Mut)
}

/// The Writer type of a value.
fn value_type(typ: &FlatType) -> WriterType {
    match typ {
        FlatType::Data(data) => data_type(data),
        FlatType::Html => unreachable!("{typ:?} is not the type of a value"),
    }
}

/// What a function or a closure produces in the Writer: Html it writes, or
/// the value or closure it returns.
fn result_type(typ: &FlatType) -> WriterResult {
    match typ {
        FlatType::Html => WriterResult::Writes,
        FlatType::Data(data) => WriterResult::Returns(Box::new(data_type(data))),
    }
}

fn data_type(typ: &FlatDataType) -> WriterType {
    match typ {
        FlatDataType::String => WriterType::String,
        FlatDataType::Bool => WriterType::Bool,
        FlatDataType::Int => WriterType::Int,
        FlatDataType::Float => WriterType::Float,
        FlatDataType::Array(element) => WriterType::Array(Box::new(data_type(element))),
        FlatDataType::Option(element) => WriterType::Option(Box::new(data_type(element))),
        FlatDataType::Tuple(elements) => {
            WriterType::Tuple(elements.iter().map(data_type).collect())
        }
        FlatDataType::Record(name) => WriterType::Record(name.clone()),
        FlatDataType::Enum(name) => WriterType::Enum(name.clone()),
        FlatDataType::Function(signature) if signature.modifier == IrModifier::Mut => {
            WriterType::UNIT
        }
        FlatDataType::Function(signature) => WriterType::Function(WriterSignature {
            parameters: signature.parameters.iter().map(parameter_type).collect(),
            result: result_type(&signature.result),
        }),
    }
}

fn type_declarations(types: &FlatTypeDeclarations) -> WriterTypeDeclarations {
    let fields = |fields: &[FlatField]| {
        fields
            .iter()
            .map(|field| WriterField {
                name: field.name.clone(),
                typ: data_type(&field.typ),
            })
            .collect()
    };
    WriterTypeDeclarations {
        records: types
            .records
            .iter()
            .map(|record| WriterRecord {
                name: record.name.clone(),
                fields: fields(&record.fields),
            })
            .collect(),
        enums: types
            .enums
            .iter()
            .map(|enumeration| WriterEnum {
                name: enumeration.name.clone(),
                variants: enumeration
                    .variants
                    .iter()
                    .map(|variant| WriterVariant {
                        name: variant.name.clone(),
                        fields: fields(&variant.fields),
                    })
                    .collect(),
            })
            .collect(),
    }
}

/// What reads a name.
#[derive(Clone, Copy)]
enum Reader {
    /// An escape or an attribute value. A constant String read here is
    /// escaped now.
    Escaped,
    /// A part of the named String concat. Folded along with the concat.
    ConcatPart(ValueId),
    /// The subject of a match that no arm binds as a whole. A tuple or
    /// record constructed here is read through its operands, if at all.
    TakenApart,
    /// Anything else.
    Value,
}

fn html_bindings(block: &FlatBlock) -> impl Iterator<Item = &FlatBinding> {
    block
        .bindings
        .iter()
        .filter(|binding| binding.binder.typ == FlatType::HTML)
}

fn value_bindings(block: &FlatBlock) -> impl Iterator<Item = &FlatBinding> {
    block
        .bindings
        .iter()
        .filter(|binding| binding.binder.typ != FlatType::HTML)
}

struct Lowerer<'a> {
    types: &'a FlatTypeDeclarations,
    lambdas: &'a [FlatLambda],
    /// Every function of the program, by id, to name it where it is called.
    callees: HashMap<FunctionId, IrFunction>,
    value_ids: ValueIdCounter,
    /// Every value binding of the program, by name and by the fresh name of
    /// each copy of it. Names are unique, so one map serves every block.
    bindings: HashMap<ValueId, &'a FlatBinding>,
    /// Every Html binding of the program, by name, to write it where it is
    /// read.
    html: HashMap<ValueId, &'a FlatBinding>,
    /// The Html parameters of every function and lambda, which take a
    /// closure that writes the Html. Html is never part of another type, so
    /// these are the only names of Html that no binding binds.
    html_parameters: HashSet<ValueId>,
    /// The type of each parameter, loop variable and binding of a pattern
    /// of data, none of which is in `bindings`.
    binder_types: HashMap<ValueId, FlatDataType>,
    /// What reads each name, once for each read.
    readers: HashMap<ValueId, Vec<Reader>>,
    /// The name a name is read through, in place of its own: the result of
    /// a match, the fresh name of a copy, the part of the subject a binding
    /// of a pattern binds in the leaf lowered last, and the parameter of the
    /// page's body for a parameter of its head.
    aliases: HashMap<ValueId, ValueId>,
    /// The names of the lets and loops lowered so far, so that a copy binds
    /// fresh ones.
    bound: HashSet<ValueId>,
    island_parameters: HashMap<FunctionId, Vec<FlatDataType>>,
    function_ids: FunctionIdCounter,
    encoding_functions: Vec<(TypeName, IrFunction)>,
}

impl<'a> Lowerer<'a> {
    fn read(&mut self, name: ValueId, reader: Reader) {
        self.readers.entry(name).or_default().push(reader);
    }

    /// Whether the name is Html.
    fn is_html(&self, name: ValueId) -> bool {
        self.html_parameters.contains(&name)
            || self
                .html
                .get(&name)
                .is_some_and(|binding| binding.binder.typ == FlatType::HTML)
    }

    // An Html parameter takes a closure, and the type of a parameter of data
    // is what a match on it needs.
    fn analyze_parameter(&mut self, binder: &IrBinder<FlatType>) {
        match &binder.typ {
            FlatType::Data(typ) => {
                self.binder_types.insert(binder.var, typ.clone());
            }
            FlatType::Html => {
                self.html_parameters.insert(binder.var);
            }
        }
    }

    fn read_args(&mut self, args: &[ValueId]) {
        for arg in args {
            if !self.is_html(*arg) {
                self.read(*arg, Reader::Value);
            }
        }
    }

    /// Record that a match reads its subject, as a whole or taken apart.
    fn read_subject(&mut self, match_: &FlatMatch) {
        let bound_whole = match_
            .arms
            .iter()
            .any(|arm| matches!(arm.pattern, Pattern::Binding(_)));
        let reader = if bound_whole {
            Reader::Value
        } else {
            Reader::TakenApart
        };
        self.read(match_.subject, reader);
    }

    /// Record the binding and what it reads.
    fn analyze_value_binding(&mut self, binding: &'a FlatBinding) {
        self.bindings.insert(binding.binder.var, binding);
        match &binding.op {
            FlatOp::Data(IrDataOp::StringConcat(parts)) => {
                for part in parts {
                    self.read(*part, Reader::ConcatPart(binding.binder.var));
                }
            }
            FlatOp::Data(op) => {
                op.for_each_operand(&mut |operand| self.read(operand, Reader::Value));
            }
            FlatOp::Call(_, args) | FlatOp::Island(_, args) => {
                for arg in args {
                    self.read(*arg, Reader::Value);
                }
            }
            FlatOp::Match(match_) => {
                self.read_subject(match_);
                for arm in &match_.arms {
                    self.analyze_pattern(&arm.pattern);
                    self.analyze_block(&arm.body);
                }
            }
            // Rendered on the empty state, a click never runs what mutates,
            // so it reads nothing.
            FlatOp::Lambda(..) if is_mut_closure(&binding.binder.typ) => {}
            FlatOp::Interval(..) | FlatOp::KeydownListener(_) => {}
            FlatOp::AssertEq(..) => unreachable!("only what tests asserts"),
            FlatOp::Lambda(_, captures) => {
                for capture in captures {
                    self.read(*capture, Reader::Value);
                }
            }
            FlatOp::Apply(closure, args) => {
                self.read(*closure, Reader::Value);
                for arg in args {
                    self.read(*arg, Reader::Value);
                }
            }
            FlatOp::State(initial) => self.read(*initial, Reader::Value),
            FlatOp::ArrayLoop(FlatArrayLoop {
                var, array, body, ..
            }) => {
                self.analyze_binder(var);
                self.read(*array, Reader::Value);
                self.analyze_block(body);
            }
            FlatOp::ArrayFold(FlatArrayFold {
                acc,
                var,
                array,
                init,
                body,
            }) => {
                self.analyze_binder(acc);
                self.analyze_binder(var);
                self.read(*array, Reader::Value);
                self.read(*init, Reader::Value);
                self.analyze_block(body);
            }
            FlatOp::OptionMap(FlatOptionMap {
                var, option, body, ..
            }) => {
                self.analyze_binder(var);
                self.read(*option, Reader::Value);
                self.analyze_block(body);
            }
            FlatOp::HtmlText(_)
            | FlatOp::HtmlSlot(_)
            | FlatOp::HtmlSeparator
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_)
            | FlatOp::HtmlFor(_) => unreachable!("an op of a value renders no Html"),
        }
    }

    /// Record the bindings of the block and what they read. Its Html is
    /// recorded first, so that a call that passes it on finds it.
    fn analyze_block(&mut self, block: &'a FlatBlock) {
        for binding in html_bindings(block) {
            self.html.insert(binding.binder.var, binding);
        }
        for binding in value_bindings(block) {
            self.analyze_value_binding(binding);
        }
        for binding in html_bindings(block) {
            match &binding.op {
                FlatOp::HtmlText(_)
                | FlatOp::HtmlSlot(_)
                | FlatOp::HtmlSeparator
                | FlatOp::HtmlConcat(_) => {}
                FlatOp::HtmlEscape(string) => self.read(*string, Reader::Escaped),
                FlatOp::HtmlElement(FlatHtmlElement {
                    attributes,
                    value,
                    checked,
                    ..
                }) => {
                    for (_, attribute) in attributes {
                        match attribute {
                            FlatAttribute::Value(value) => {
                                self.read(*value, Reader::Escaped);
                            }
                            FlatAttribute::Presence(present) => {
                                self.read(*present, Reader::Value);
                            }
                            FlatAttribute::Constant(_) => {}
                        }
                    }
                    if let Some(value) = value {
                        self.read(*value, Reader::Escaped);
                    }
                    if let Some(checked) = checked {
                        self.read(*checked, Reader::Value);
                    }
                }
                FlatOp::Match(match_) => {
                    self.read_subject(match_);
                    for arm in &match_.arms {
                        self.analyze_pattern(&arm.pattern);
                        self.analyze_block(&arm.body);
                    }
                }
                FlatOp::HtmlFor(FlatFor {
                    var, array, body, ..
                }) => {
                    if let Some(binder) = var {
                        self.analyze_binder(binder);
                    }
                    self.read(*array, Reader::Value);
                    self.analyze_block(body);
                }
                FlatOp::Call(_, args) | FlatOp::Island(_, args) => self.read_args(args),
                FlatOp::Apply(closure, args) => {
                    self.read(*closure, Reader::Value);
                    self.read_args(args);
                }
                FlatOp::Lambda(..) => unreachable!("a closure is bound, not written"),
                FlatOp::Data(_)
                | FlatOp::State(_)
                | FlatOp::Interval(..)
                | FlatOp::KeydownListener(_)
                | FlatOp::AssertEq(..)
                | FlatOp::ArrayLoop(_)
                | FlatOp::ArrayFold(_)
                | FlatOp::OptionMap(_) => {
                    unreachable!("Html is not bound by an op of a value")
                }
            }
        }
        if !self.is_html(block.result) {
            self.read(block.result, Reader::Value);
        }
    }

    /// Record the types of the names a pattern binds.
    fn analyze_pattern(&mut self, pattern: &FlatPattern) {
        pattern.for_each_binding(&mut |binder| self.analyze_binder(binder));
    }

    /// Record the type of a name a loop or a pattern binds.
    fn analyze_binder(&mut self, binder: &IrBinder<FlatDataType>) {
        self.binder_types.insert(binder.var, binder.typ.clone());
    }

    /// Whether the binding is written or folded where it is read, rather
    /// than bound to its name: a string constant or concat that only
    /// escapes, attribute values and folded concats read, or a tuple or
    /// record that only matches read, none of them binding it as a whole.
    fn folded(&self, name: ValueId) -> bool {
        let (Some(readers), Some(binding)) = (self.readers.get(&name), self.bindings.get(&name))
        else {
            return false;
        };
        match binding.op {
            FlatOp::Data(IrDataOp::StringLiteral(_) | IrDataOp::StringConcat(_)) => {
                readers.iter().all(|reader| match reader {
                    Reader::Escaped => true,
                    Reader::ConcatPart(concat) => self.folded(*concat),
                    Reader::TakenApart | Reader::Value => false,
                })
            }
            FlatOp::Data(IrDataOp::Tuple(_) | IrDataOp::Record(..)) => readers
                .iter()
                .all(|reader| matches!(reader, Reader::TakenApart)),
            _ => false,
        }
    }

    /// The Writer name for reading a name.
    fn name(&self, name: ValueId) -> ValueId {
        self.aliases.get(&name).copied().unwrap_or(name)
    }

    /// The name a let or a loop binds in place of `name`: `name` itself the
    /// first time, and after that a fresh one, which the copy reads in its
    /// place and which names the binding of `name`, if it has one.
    fn bind(&mut self, name: ValueId) -> ValueId {
        if self.bound.insert(name) {
            return name;
        }
        let fresh = self.value_ids.next();
        if let Some(binding) = self.bindings.get(&name).copied() {
            self.bindings.insert(fresh, binding);
        }
        self.aliases.insert(name, fresh);
        fresh
    }

    /// Lower a page from the entrypoints it points at. The page takes the
    /// body's parameters, and the head reads them in place of its own.
    fn lower_page(
        &mut self,
        name: TypeName,
        head: Option<&'a FlatEntrypoint>,
        body: &'a FlatEntrypoint,
        shell: Option<&DocumentShell>,
    ) -> WriterPageDeclaration {
        let head = head.map(|head| {
            for (from, to) in head.parameters.iter().zip(&body.parameters) {
                self.aliases.insert(from.binder.var, to.binder.var);
            }
            &head.body
        });
        let mut statements = Vec::new();
        match shell {
            Some(shell) => {
                statements.push(WriterStmt::Write(shell.before_head.clone()));
                if let Some(head) = head {
                    self.write_block(head, &mut statements);
                }
                statements.push(WriterStmt::Write(shell.after_head.clone()));
                self.write_block(&body.body, &mut statements);
                statements.push(WriterStmt::Write(shell.after_body.to_string()));
            }
            None => {
                if let Some(head) = head {
                    self.write_block(head, &mut statements);
                }
                self.write_block(&body.body, &mut statements);
            }
        }
        WriterPageDeclaration {
            name,
            parameters: body
                .parameters
                .iter()
                .map(|param| IrParameter {
                    name: param.name.clone(),
                    binder: IrBinder {
                        var: param.binder.var,
                        typ: data_type(&param.binder.typ),
                    },
                })
                .collect(),
            body: statements,
        }
    }

    fn write_encoded(&mut self, value: ValueId, typ: &FlatDataType, out: &mut Vec<WriterStmt>) {
        match typ {
            FlatDataType::String => out.push(WriterStmt::WriteEncodedString(value)),
            FlatDataType::Float => {
                write(out, "{\"$f\":");
                out.push(WriterStmt::WriteEncodedFloat(value));
                write(out, "}");
            }
            FlatDataType::Int => {
                let text = self.value_ids.next();
                out.push(WriterStmt::Let(IrBinding {
                    binder: IrBinder {
                        var: text,
                        typ: WriterType::String,
                    },
                    op: WriterOp::Data(IrDataOp::IntToString(value)),
                }));
                out.push(WriterStmt::WriteString(text));
            }
            FlatDataType::Bool => out.push(WriterStmt::Match(WriterSwitch::Bool {
                subject: value,
                true_body: vec![WriterStmt::Write("true".to_string())],
                false_body: vec![WriterStmt::Write("false".to_string())],
            })),
            FlatDataType::Array(element) => {
                let pair = data_type(&FlatDataType::Tuple(vec![
                    FlatDataType::Int,
                    (**element).clone(),
                ]));
                let pairs = self.value_ids.next();
                let zero = self.value_ids.next();
                out.push(WriterStmt::Let(IrBinding {
                    binder: IrBinder {
                        var: pairs,
                        typ: WriterType::Array(Box::new(pair.clone())),
                    },
                    op: WriterOp::Data(IrDataOp::ArrayEnumerate(value)),
                }));
                out.push(WriterStmt::Let(IrBinding {
                    binder: IrBinder {
                        var: zero,
                        typ: WriterType::Int,
                    },
                    op: WriterOp::Data(IrDataOp::IntLiteral(0)),
                }));
                write(out, "[");
                let var = self.value_ids.next();
                let index = self.value_ids.next();
                let item = self.value_ids.next();
                let first = self.value_ids.next();
                let mut body = vec![
                    WriterStmt::Let(IrBinding {
                        binder: IrBinder {
                            var: index,
                            typ: WriterType::Int,
                        },
                        op: WriterOp::Data(IrDataOp::TupleIndex(var, 0)),
                    }),
                    WriterStmt::Let(IrBinding {
                        binder: IrBinder {
                            var: item,
                            typ: data_type(element),
                        },
                        op: WriterOp::Data(IrDataOp::TupleIndex(var, 1)),
                    }),
                    WriterStmt::Let(IrBinding {
                        binder: IrBinder {
                            var: first,
                            typ: WriterType::Bool,
                        },
                        op: WriterOp::Data(IrDataOp::Equals(FlatDataType::Int, index, zero)),
                    }),
                    WriterStmt::Match(WriterSwitch::Bool {
                        subject: first,
                        true_body: Vec::new(),
                        false_body: vec![WriterStmt::Write(",".to_string())],
                    }),
                ];
                self.write_encoded(item, element, &mut body);
                out.push(WriterStmt::HtmlFor(WriterFor {
                    var: Some(IrBinder { var, typ: pair }),
                    array: pairs,
                    body,
                }));
                write(out, "]");
            }
            FlatDataType::Option(inner) => {
                let var = self.value_ids.next();
                let mut some_arm_body = Vec::new();
                write(&mut some_arm_body, "{\"_tag\":\"Some\",\"value\":");
                self.write_encoded(var, inner, &mut some_arm_body);
                write(&mut some_arm_body, "}");
                out.push(WriterStmt::Match(WriterSwitch::Option {
                    subject: value,
                    some_arm_binding: Some(IrBinder {
                        var,
                        typ: data_type(inner),
                    }),
                    some_arm_body,
                    none_arm_body: vec![WriterStmt::Write("{\"_tag\":\"None\"}".to_string())],
                }));
            }
            FlatDataType::Tuple(elements) => {
                write(out, "[");
                for (index, element) in elements.iter().enumerate() {
                    if index > 0 {
                        write(out, ",");
                    }
                    let item = self.value_ids.next();
                    out.push(WriterStmt::Let(IrBinding {
                        binder: IrBinder {
                            var: item,
                            typ: data_type(element),
                        },
                        op: WriterOp::Data(IrDataOp::TupleIndex(value, index)),
                    }));
                    self.write_encoded(item, element, out);
                }
                write(out, "]");
            }
            FlatDataType::Record(name) | FlatDataType::Enum(name) => {
                let function = match self.encoding_functions.iter().find(|(typ, _)| typ == name) {
                    Some((_, function)) => function.clone(),
                    None => {
                        let function = IrFunction::new(
                            self.function_ids.next(),
                            FunctionName::new(CheapString::new(format!("Encode{}", name.as_str())))
                                .expect("a type name prefixed with Encode is a function name"),
                        );
                        self.encoding_functions
                            .push((name.clone(), function.clone()));
                        function
                    }
                };
                out.push(WriterStmt::WriteFunction(function, vec![value]));
            }
            FlatDataType::Function(_) => unreachable!("an island argument is data"),
        }
    }

    fn encoding_function_declaration(
        &mut self,
        name: &TypeName,
        function: IrFunction,
    ) -> WriterFunctionDeclaration {
        let value = self.value_ids.next();
        let mut body = Vec::new();
        let types = self.types;
        let typ = match types.records.iter().find(|record| record.name == *name) {
            Some(record) => {
                write(&mut body, "{");
                for (index, field) in record.fields.iter().enumerate() {
                    let separator = if index > 0 { "," } else { "" };
                    write(
                        &mut body,
                        &format!("{separator}\"{}\":", field.name.as_str()),
                    );
                    let item = self.value_ids.next();
                    body.push(WriterStmt::Let(IrBinding {
                        binder: IrBinder {
                            var: item,
                            typ: data_type(&field.typ),
                        },
                        op: WriterOp::Data(IrDataOp::FieldAccess(value, field.name.clone())),
                    }));
                    self.write_encoded(item, &field.typ, &mut body);
                }
                write(&mut body, "}");
                WriterType::Record(name.clone())
            }
            None => {
                let enumeration = types
                    .enums
                    .iter()
                    .find(|enumeration| enumeration.name == *name)
                    .expect("an encoded type is declared");
                let arms = enumeration
                    .variants
                    .iter()
                    .map(|variant| {
                        let mut arm = Vec::new();
                        write(
                            &mut arm,
                            &format!("{{\"_tag\":\"{}\"", variant.name.as_str()),
                        );
                        let mut bindings = Vec::new();
                        for field in &variant.fields {
                            let var = self.value_ids.next();
                            write(&mut arm, &format!(",\"{}\":", field.name.as_str()));
                            self.write_encoded(var, &field.typ, &mut arm);
                            bindings.push((
                                field.name.clone(),
                                IrBinder {
                                    var,
                                    typ: data_type(&field.typ),
                                },
                            ));
                        }
                        write(&mut arm, "}");
                        WriterEnumMatchArm {
                            pattern: WriterEnumPattern::Variant {
                                type_name: name.clone(),
                                variant_name: variant.name.clone(),
                            },
                            bindings,
                            body: arm,
                        }
                    })
                    .collect();
                body.push(WriterStmt::Match(WriterSwitch::Enum {
                    subject: value,
                    arms,
                }));
                WriterType::Enum(name.clone())
            }
        };
        WriterFunctionDeclaration {
            function,
            parameters: vec![IrParameter {
                name: AttributeName::new(CheapString::new("value".to_string()))
                    .expect("value is an attribute name"),
                binder: IrBinder { var: value, typ },
            }],
            return_type: WriterResult::Writes,
            body: WriterFunctionBody::Writes(body),
        }
    }

    /// Lower a function declaration, choosing the calling convention from
    /// its kind. Html compiles to destination passing, a value to an
    /// ordinary value returning function.
    fn lower_function(&mut self, decl: &'a FlatFunction) -> WriterFunctionDeclaration {
        if decl.return_type == FlatType::HTML {
            let mut statements = Vec::new();
            self.write_block(&decl.body, &mut statements);
            return WriterFunctionDeclaration {
                function: decl.function.clone(),
                parameters: decl
                    .parameters
                    .iter()
                    .map(|param| IrParameter {
                        name: param.name.clone(),
                        binder: IrBinder {
                            var: param.binder.var,
                            typ: parameter_type(&param.binder.typ),
                        },
                    })
                    .collect(),
                return_type: WriterResult::Writes,
                body: WriterFunctionBody::Writes(statements),
            };
        }
        let body = &decl.body;
        let mut bindings = Vec::new();
        self.lower_value_bindings(&body.bindings, &mut bindings);
        WriterFunctionDeclaration {
            function: decl.function.clone(),
            parameters: decl
                .parameters
                .iter()
                .map(|param| IrParameter {
                    name: param.name.clone(),
                    binder: IrBinder {
                        var: param.binder.var,
                        typ: parameter_type(&param.binder.typ),
                    },
                })
                .collect(),
            return_type: result_type(&decl.return_type),
            body: WriterFunctionBody::Returns(WriterBlock {
                bindings,
                result: self.name(body.result),
            }),
        }
    }

    /// Lower the bindings to lets, folding the results of matches into their
    /// readers and leaving out the bindings folded where they are read.
    fn lower_value_bindings(
        &mut self,
        bindings: &'a [FlatBinding],
        out: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) {
        for binding in bindings {
            if binding.binder.typ != FlatType::HTML {
                self.lower_value_binding(binding, out);
            }
        }
    }

    fn lower_value_binding(
        &mut self,
        binding: &'a FlatBinding,
        out: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) {
        if self.folded(binding.binder.var) {
            return;
        }
        let binder_type = &binding.binder.typ;
        let op = match &binding.op {
            FlatOp::State(initial) => {
                let setter = self.value_ids.next();
                out.push(IrBinding {
                    binder: IrBinder {
                        var: setter,
                        typ: WriterType::UNIT,
                    },
                    op: WriterOp::Data(IrDataOp::Tuple(Vec::new())),
                });
                WriterOp::Data(IrDataOp::Tuple(vec![self.name(*initial), setter]))
            }
            FlatOp::Match(match_) => {
                let typ = value_type(binder_type);
                let alias = self.lower_data_match(match_, &typ, out);
                self.aliases.insert(binding.binder.var, alias);
                return;
            }
            FlatOp::Lambda(..) if is_mut_closure(binder_type) => {
                WriterOp::Data(IrDataOp::Tuple(Vec::new()))
            }
            FlatOp::Interval(..) | FlatOp::KeydownListener(_) => {
                WriterOp::Data(IrDataOp::Tuple(Vec::new()))
            }
            FlatOp::AssertEq(..) => unreachable!("only what tests asserts"),
            FlatOp::Call(function, args) | FlatOp::Island(function, args) => WriterOp::Call(
                self.callees[function].clone(),
                args.iter().map(|arg| self.name(*arg)).collect(),
            ),
            FlatOp::Data(op) => {
                let mut op = op.clone();
                op.for_each_operand_mut(&mut |name| *name = self.name(*name));
                WriterOp::Data(op)
            }
            FlatOp::Lambda(id, captures) => {
                let lambdas = self.lambdas;
                let lambda = lambdas.iter().find(|lambda| lambda.id == *id).unwrap();
                for (binder, capture) in lambda.captures.iter().zip(captures) {
                    let name = self.name(*capture);
                    self.aliases.insert(binder.var, name);
                }
                let parameters = self.bind_parameters(&lambda.parameters);
                let body = if writes_html(binder_type) {
                    let mut statements = Vec::new();
                    self.write_block(&lambda.body, &mut statements);
                    WriterFunctionBody::Writes(statements)
                } else {
                    let mut bindings = Vec::new();
                    self.lower_value_bindings(&lambda.body.bindings, &mut bindings);
                    WriterFunctionBody::Returns(WriterBlock {
                        bindings,
                        result: self.name(lambda.body.result),
                    })
                };
                WriterOp::Lambda(IrLambda {
                    parameters: parameters
                        .into_iter()
                        .map(|param| IrBinder {
                            var: param.var,
                            typ: parameter_type(&param.typ),
                        })
                        .collect(),
                    body,
                })
            }
            FlatOp::Apply(closure, args) => WriterOp::Apply(
                self.name(*closure),
                args.iter().map(|arg| self.name(*arg)).collect(),
            ),
            FlatOp::ArrayLoop(FlatArrayLoop {
                kind,
                var,
                array,
                body,
            }) => {
                let array = self.name(*array);
                let var = IrBinder {
                    var: self.bind(var.var),
                    typ: data_type(&var.typ),
                };
                let mut bindings = Vec::new();
                self.lower_value_bindings(&body.bindings, &mut bindings);
                WriterOp::ArrayLoop(WriterArrayLoop {
                    kind: *kind,
                    var,
                    array,
                    body: WriterBlock {
                        bindings,
                        result: self.name(body.result),
                    },
                })
            }
            FlatOp::ArrayFold(FlatArrayFold {
                acc,
                var,
                array,
                init,
                body,
            }) => {
                let array = self.name(*array);
                let init = self.name(*init);
                let acc = IrBinder {
                    var: self.bind(acc.var),
                    typ: data_type(&acc.typ),
                };
                let var = IrBinder {
                    var: self.bind(var.var),
                    typ: data_type(&var.typ),
                };
                let mut bindings = Vec::new();
                self.lower_value_bindings(&body.bindings, &mut bindings);
                WriterOp::ArrayFold(WriterArrayFold {
                    acc,
                    var,
                    array,
                    init,
                    body: WriterBlock {
                        bindings,
                        result: self.name(body.result),
                    },
                })
            }
            FlatOp::OptionMap(FlatOptionMap {
                kind,
                var,
                option,
                body,
            }) => {
                let subject = self.name(*option);
                let binder = IrBinder {
                    var: self.bind(var.var),
                    typ: data_type(&var.typ),
                };
                let mut some_lets = Vec::new();
                self.lower_value_bindings(&body.bindings, &mut some_lets);
                let some = match kind {
                    OptionMapKind::Map => {
                        let some = self.value_ids.next();
                        some_lets.push(IrBinding {
                            binder: IrBinder {
                                var: some,
                                typ: value_type(binder_type),
                            },
                            op: WriterOp::Data(IrDataOp::OptionSome(self.name(body.result))),
                        });
                        some
                    }
                    OptionMapKind::AndThen => self.name(body.result),
                };
                let none = self.value_ids.next();
                WriterOp::Match(WriterSwitch::Option {
                    subject,
                    some_arm_binding: Some(binder),
                    some_arm_body: WriterBlock {
                        bindings: some_lets,
                        result: some,
                    },
                    none_arm_body: WriterBlock {
                        bindings: vec![IrBinding {
                            binder: IrBinder {
                                var: none,
                                typ: value_type(binder_type),
                            },
                            op: WriterOp::Data(IrDataOp::OptionNone),
                        }],
                        result: none,
                    },
                })
            }
            FlatOp::HtmlText(_)
            | FlatOp::HtmlSlot(_)
            | FlatOp::HtmlSeparator
            | FlatOp::HtmlEscape(_)
            | FlatOp::HtmlConcat(_)
            | FlatOp::HtmlElement(_)
            | FlatOp::HtmlFor(_) => unreachable!("an op of a value renders no Html"),
        };
        out.push(IrBinding {
            binder: IrBinder {
                var: self.bind(binding.binder.var),
                typ: value_type(binder_type),
            },
            op,
        });
    }

    // The parameters of a lambda, binding fresh names in a copy.
    fn bind_parameters<T: Clone>(&mut self, parameters: &[IrBinder<T>]) -> Vec<IrBinder<T>> {
        parameters
            .iter()
            .map(|param| IrBinder {
                var: self.bind(param.var),
                typ: param.typ.clone(),
            })
            .collect()
    }

    /// The names a call passes. The Html for an Html parameter becomes a
    /// closure that writes it, bound by a let appended to `lets`, except Html
    /// that only applies a closure without parameters, which passes that
    /// closure on.
    fn lower_args(
        &mut self,
        args: &[ValueId],
        lets: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) -> Vec<ValueId> {
        let mut names = Vec::new();
        for arg in args {
            if !self.is_html(*arg) {
                names.push(self.name(*arg));
                continue;
            }
            let mut body = Vec::new();
            self.write_html(*arg, &mut body);
            let name = match body.as_slice() {
                [WriterStmt::WriteApply(closure, args)] if args.is_empty() => *closure,
                _ => {
                    let name = self.value_ids.next();
                    lets.push(IrBinding {
                        binder: IrBinder {
                            var: name,
                            typ: WriterType::Function(WriterSignature {
                                parameters: Vec::new(),
                                result: WriterResult::Writes,
                            }),
                        },
                        op: WriterOp::Lambda(IrLambda {
                            parameters: Vec::new(),
                            body: WriterFunctionBody::Writes(body),
                        }),
                    });
                    name
                }
            };
            names.push(name);
        }
        names
    }

    /// The decision tree of a match, the case variables its leaves use and
    /// the parts of the subject bound before the tree, which is the subject
    /// itself.
    fn compile_match(
        &self,
        match_: &FlatMatch,
    ) -> (
        Decision<IrBinder<FlatDataType>, FlatDataType>,
        HashSet<CaseVar>,
        HashMap<CaseVar, ValueId>,
    ) {
        let patterns: Vec<_> = match_.arms.iter().map(|arm| arm.pattern.clone()).collect();
        let subject_type = match self.bindings.get(&match_.subject) {
            Some(binding) => {
                let Some(typ) = binding.binder.typ.as_data() else {
                    unreachable!("a match subject is data");
                };
                typ.clone()
            }
            None => self.binder_types[&match_.subject].clone(),
        };
        let decision = compile_decision_tree(self.types, &patterns, subject_type);
        let mut used = HashSet::new();
        decision.collect_used(&mut used);
        let parts = HashMap::from([(CaseVar(0), self.name(match_.subject))]);
        (decision, used, parts)
    }

    /// Bind the fields of a record that a switch of the tree takes apart
    /// and that are in `used`, with the lets that read them appended to
    /// `lets`. A record the program constructs is taken apart through the
    /// operands of its constructor.
    fn take_apart_record(
        &mut self,
        record: ValueId,
        fields: &[FieldBinding<FlatDataType>],
        used: &HashSet<CaseVar>,
        parts: &mut HashMap<CaseVar, ValueId>,
        lets: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) {
        let constructed = match self.bindings.get(&record).copied() {
            Some(IrBinding {
                op: FlatOp::Data(IrDataOp::Record(operands)),
                ..
            }) => Some(operands),
            _ => None,
        };
        for field in fields {
            if !used.contains(&field.var.id) {
                continue;
            }
            let part = match constructed {
                Some(constructed) => {
                    let (_, value) = constructed
                        .iter()
                        .find(|(name, _)| *name == field.field_name)
                        .expect("a record has the fields of its type");
                    self.name(*value)
                }
                None => {
                    let name = self.value_ids.next();
                    lets.push(IrBinding {
                        binder: IrBinder {
                            var: name,
                            typ: data_type(&field.var.typ),
                        },
                        op: WriterOp::Data(IrDataOp::FieldAccess(record, field.field_name.clone())),
                    });
                    name
                }
            };
            parts.insert(field.var.id, part);
        }
    }

    /// Bind the elements of a tuple that a switch of the tree takes apart
    /// and that are in `used`, with the lets that read them appended to
    /// `lets`. A tuple the program constructs is taken apart through the
    /// operands of its constructor.
    fn take_apart_tuple(
        &mut self,
        tuple: ValueId,
        elements: &[Variable<FlatDataType>],
        used: &HashSet<CaseVar>,
        parts: &mut HashMap<CaseVar, ValueId>,
        lets: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) {
        let constructed = match self.bindings.get(&tuple).copied() {
            Some(IrBinding {
                op: FlatOp::Data(IrDataOp::Tuple(operands)),
                ..
            }) => Some(operands),
            _ => None,
        };
        for (index, element) in elements.iter().enumerate() {
            if !used.contains(&element.id) {
                continue;
            }
            let part = match constructed {
                Some(constructed) => self.name(constructed[index]),
                None => {
                    let name = self.value_ids.next();
                    lets.push(IrBinding {
                        binder: IrBinder {
                            var: name,
                            typ: data_type(&element.typ),
                        },
                        op: WriterOp::Data(IrDataOp::TupleIndex(tuple, index)),
                    });
                    name
                }
            };
            parts.insert(element.id, part);
        }
    }

    /// The name of the result of a value match of type `typ`, with the lets
    /// that compute it appended to `lets`.
    fn lower_data_match(
        &mut self,
        match_: &'a FlatMatch,
        typ: &WriterType,
        lets: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) -> ValueId {
        let (decision, used, mut parts) = self.compile_match(match_);
        self.lower_data_decision(&decision, &match_.arms, typ, &used, &mut parts, lets)
    }

    /// The name of the value a decision tree of a match of type `typ`
    /// selects from the arms, with the lets that compute it appended to
    /// `lets`. `parts` holds the name of the part of the subject each case
    /// variable bound so far stands for. A case variable that is not in
    /// `used` is not bound.
    fn lower_data_decision(
        &mut self,
        decision: &Decision<IrBinder<FlatDataType>, FlatDataType>,
        arms: &'a [FlatMatchArm],
        typ: &WriterType,
        used: &HashSet<CaseVar>,
        parts: &mut HashMap<CaseVar, ValueId>,
        lets: &mut Vec<IrBinding<WriterType, WriterOp>>,
    ) -> ValueId {
        let switch = match decision {
            Decision::Success(body) => {
                for binding in &body.bindings {
                    self.aliases
                        .insert(binding.binder.var, parts[&binding.source]);
                }
                let block = &arms[body.value].body;
                self.lower_value_bindings(&block.bindings, lets);
                return self.name(block.result);
            }

            Decision::SwitchRecord { variable, case } => {
                let record = parts[&variable.id];
                self.take_apart_record(record, &case.bindings, used, parts, lets);
                return self.lower_data_decision(&case.body, arms, typ, used, parts, lets);
            }

            Decision::SwitchTuple { variable, case } => {
                let tuple = parts[&variable.id];
                self.take_apart_tuple(tuple, &case.elements, used, parts, lets);
                return self.lower_data_decision(&case.body, arms, typ, used, parts, lets);
            }

            Decision::SwitchBool {
                variable,
                true_case,
                false_case,
            } => {
                let mut true_lets = Vec::new();
                let true_result = self.lower_data_decision(
                    &true_case.body,
                    arms,
                    typ,
                    used,
                    parts,
                    &mut true_lets,
                );
                let mut false_lets = Vec::new();
                let false_result = self.lower_data_decision(
                    &false_case.body,
                    arms,
                    typ,
                    used,
                    parts,
                    &mut false_lets,
                );
                WriterSwitch::Bool {
                    subject: parts[&variable.id],
                    true_body: WriterBlock {
                        bindings: true_lets,
                        result: true_result,
                    },
                    false_body: WriterBlock {
                        bindings: false_lets,
                        result: false_result,
                    },
                }
            }

            Decision::SwitchOption {
                variable,
                some_case,
                none_case,
            } => {
                let some_arm_binding =
                    self.bind_part(some_case.var.id, &some_case.var.typ, used, parts);
                let mut some_lets = Vec::new();
                let some_result = self.lower_data_decision(
                    &some_case.body,
                    arms,
                    typ,
                    used,
                    parts,
                    &mut some_lets,
                );
                let mut none_lets = Vec::new();
                let none_result = self.lower_data_decision(
                    &none_case.body,
                    arms,
                    typ,
                    used,
                    parts,
                    &mut none_lets,
                );
                WriterSwitch::Option {
                    subject: parts[&variable.id],
                    some_arm_binding,
                    some_arm_body: WriterBlock {
                        bindings: some_lets,
                        result: some_result,
                    },
                    none_arm_body: WriterBlock {
                        bindings: none_lets,
                        result: none_result,
                    },
                }
            }

            Decision::SwitchEnum { variable, cases } => {
                let mut enum_arms = Vec::new();
                for case in cases {
                    let mut bindings = Vec::new();
                    for binding in &case.bindings {
                        if let Some(binder) =
                            self.bind_part(binding.var.id, &binding.var.typ, used, parts)
                        {
                            bindings.push((binding.field_name.clone(), binder));
                        }
                    }
                    let mut case_lets = Vec::new();
                    let result = self.lower_data_decision(
                        &case.body,
                        arms,
                        typ,
                        used,
                        parts,
                        &mut case_lets,
                    );
                    enum_arms.push(WriterEnumMatchArm {
                        pattern: WriterEnumPattern::Variant {
                            type_name: case.type_name.clone(),
                            variant_name: case.variant_name.clone(),
                        },
                        bindings,
                        body: WriterBlock {
                            bindings: case_lets,
                            result,
                        },
                    });
                }
                WriterSwitch::Enum {
                    subject: parts[&variable.id],
                    arms: enum_arms,
                }
            }

            Decision::SwitchLiteral {
                variable,
                cases,
                fallback,
            } => {
                let mut literal_arms = Vec::new();
                for case in cases {
                    let mut case_lets = Vec::new();
                    let result = self.lower_data_decision(
                        &case.body,
                        arms,
                        typ,
                        used,
                        parts,
                        &mut case_lets,
                    );
                    literal_arms.push((
                        case.literal.clone(),
                        WriterBlock {
                            bindings: case_lets,
                            result,
                        },
                    ));
                }
                let mut fallback_lets = Vec::new();
                let fallback_result =
                    self.lower_data_decision(fallback, arms, typ, used, parts, &mut fallback_lets);
                WriterSwitch::Literal {
                    subject: parts[&variable.id],
                    arms: literal_arms,
                    fallback: WriterBlock {
                        bindings: fallback_lets,
                        result: fallback_result,
                    },
                }
            }
        };
        let name = self.value_ids.next();
        lets.push(IrBinding {
            binder: IrBinder {
                var: name,
                typ: typ.clone(),
            },
            op: WriterOp::Match(switch),
        });
        name
    }

    /// The variable for a part of the subject that an arm of a switch holds.
    /// A used part is bound to a fresh name, which becomes the name of
    /// the part.
    fn bind_part(
        &mut self,
        part: CaseVar,
        typ: &FlatDataType,
        used: &HashSet<CaseVar>,
        parts: &mut HashMap<CaseVar, ValueId>,
    ) -> Option<IrBinder<WriterType>> {
        if !used.contains(&part) {
            return None;
        }
        let binder = self.value_ids.next();
        parts.insert(part, binder);
        Some(IrBinder {
            var: binder,
            typ: data_type(typ),
        })
    }

    /// Write a block: the lets of its values, then its result.
    fn write_block(&mut self, block: &'a FlatBlock, out: &mut Vec<WriterStmt>) {
        let mut lets = Vec::new();
        self.lower_value_bindings(&block.bindings, &mut lets);
        out.extend(lets.into_iter().map(WriterStmt::Let));
        self.write_html(block.result, out);
    }

    /// Write a String name escaped. A folded constant is escaped now, and a
    /// folded concat part by part, so only what varies is escaped when the
    /// page renders.
    fn write_escaped(&mut self, name: ValueId, out: &mut Vec<WriterStmt>) {
        if !self.folded(name) {
            out.push(WriterStmt::WriteString(self.name(name)));
            return;
        }
        match &self.bindings[&name].op {
            FlatOp::Data(IrDataOp::StringLiteral(value)) => {
                let mut content = String::new();
                write_escaped_html(value.as_str(), &mut content).unwrap();
                write(out, &content);
            }
            FlatOp::Data(IrDataOp::StringConcat(parts)) => {
                for part in parts {
                    self.write_escaped(*part, out);
                }
            }
            op => unreachable!("a folded string is a constant or a concat, not {op:?}"),
        }
    }

    /// Write the Html that `html` names: an application of the closure an
    /// Html parameter takes, or the writes of the op of its binding.
    fn write_html(&mut self, html: ValueId, out: &mut Vec<WriterStmt>) {
        if self.html_parameters.contains(&html) {
            out.push(WriterStmt::WriteApply(self.name(html), Vec::new()));
            return;
        }
        let binding = *self
            .html
            .get(&html)
            .unwrap_or_else(|| panic!("{html:?} is read as Html but is not Html"));
        match &binding.op {
            FlatOp::HtmlText(text) => {
                let mut escaped = String::new();
                write_escaped_html(text.as_str(), &mut escaped).unwrap();
                write(out, &escaped);
            }

            FlatOp::HtmlSlot(content) => {
                write(out, &format!("<!--{}-->", MarkerKind::Open.data()));
                self.write_html(*content, out);
                write(out, &format!("<!--{}-->", MarkerKind::Close.data()));
            }

            FlatOp::HtmlSeparator => {
                write(out, &format!("<!--{}-->", MarkerKind::Separator.data()));
            }

            FlatOp::HtmlEscape(string) => self.write_escaped(*string, out),

            FlatOp::HtmlConcat(parts) => {
                for part in parts {
                    self.write_html(*part, out);
                }
            }

            FlatOp::HtmlElement(element) => self.write_element(element, out),

            FlatOp::Match(match_) => {
                let (decision, used, mut parts) = self.compile_match(match_);
                self.write_decision(&decision, &match_.arms, &used, &mut parts, out);
            }

            FlatOp::HtmlFor(FlatFor {
                var,
                array,
                body,
                key: _,
            }) => {
                let array = self.name(*array);
                let var = var.as_ref().map(|var| IrBinder {
                    var: self.bind(var.var),
                    typ: data_type(&var.typ),
                });
                let mut statements = Vec::new();
                self.write_block(body, &mut statements);
                out.push(WriterStmt::HtmlFor(WriterFor {
                    var,
                    array,
                    body: statements,
                }));
            }

            FlatOp::Call(function, args) => {
                let mut lets = Vec::new();
                let args = self.lower_args(args, &mut lets);
                out.extend(lets.into_iter().map(WriterStmt::Let));
                out.push(WriterStmt::WriteFunction(
                    self.callees[function].clone(),
                    args,
                ));
            }

            FlatOp::Island(function, args) => {
                let mut lets = Vec::new();
                let args = self.lower_args(args, &mut lets);
                out.extend(lets.into_iter().map(WriterStmt::Let));
                write(
                    out,
                    &format!(
                        "<!--{}{}[[",
                        MarkerKind::IslandOpen.data(),
                        function.index()
                    ),
                );
                let parameters = self.island_parameters[function].clone();
                for (index, (typ, arg)) in parameters.iter().zip(&args).enumerate() {
                    if index > 0 {
                        write(out, ",");
                    }
                    self.write_encoded(*arg, typ, out);
                }
                write(out, "]]-->");
                out.push(WriterStmt::WriteFunction(
                    self.callees[function].clone(),
                    args,
                ));
                write(out, &format!("<!--{}-->", MarkerKind::IslandClose.data()));
            }

            FlatOp::Apply(closure, args) => {
                let mut lets = Vec::new();
                let args = self.lower_args(args, &mut lets);
                out.extend(lets.into_iter().map(WriterStmt::Let));
                out.push(WriterStmt::WriteApply(self.name(*closure), args));
            }

            FlatOp::Lambda(..) => unreachable!("a closure is bound, not written"),
            FlatOp::Data(_)
            | FlatOp::State(_)
            | FlatOp::Interval(..)
            | FlatOp::KeydownListener(_)
            | FlatOp::AssertEq(..)
            | FlatOp::ArrayLoop(_)
            | FlatOp::ArrayFold(_)
            | FlatOp::OptionMap(_) => {
                unreachable!("Html is not bound by an op of a value")
            }
        }
    }

    fn write_element(&mut self, element: &'a FlatHtmlElement, out: &mut Vec<WriterStmt>) {
        let FlatHtmlElement {
            element,
            attributes,
            children,
            value,
            checked,
            on_click: _,
            on_input: _,
            on_keydown: _,
            on_focusin: _,
            on_focusout: _,
        } = element;
        // The element's writes merge among themselves first, so a constant
        // write grows across an element boundary only where the whole
        // element fits.
        let mut unit = Vec::new();
        write(&mut unit, &format!("<{}", element.as_str()));
        for (name, attribute) in attributes {
            match attribute {
                FlatAttribute::Value(value) => {
                    write(&mut unit, &format!(" {}=\"", name.as_str()));
                    self.write_escaped(*value, &mut unit);
                    write(&mut unit, "\"");
                }
                FlatAttribute::Presence(present) => {
                    let mut true_body = Vec::new();
                    write(&mut true_body, &format!(" {}", name.as_str()));
                    unit.push(WriterStmt::Match(WriterSwitch::Bool {
                        subject: self.name(*present),
                        true_body,
                        false_body: Vec::new(),
                    }));
                }
                FlatAttribute::Constant(Some(value)) => {
                    let mut escaped = String::new();
                    write_escaped_html(value.as_str(), &mut escaped).unwrap();
                    write(&mut unit, &format!(" {}=\"{escaped}\"", name.as_str()));
                }
                FlatAttribute::Constant(None) => write(&mut unit, &format!(" {}", name.as_str())),
            }
        }
        if let Some(value) = value.filter(|_| !element.writes_value_as_content()) {
            write(&mut unit, " value=\"");
            self.write_escaped(value, &mut unit);
            write(&mut unit, "\"");
        }
        if let Some(checked) = checked {
            let mut true_body = Vec::new();
            write(&mut true_body, " checked");
            unit.push(WriterStmt::Match(WriterSwitch::Bool {
                subject: self.name(*checked),
                true_body,
                false_body: Vec::new(),
            }));
        }
        write(
            &mut unit,
            if element.drops_leading_newline() {
                ">\n"
            } else {
                ">"
            },
        );
        if let Some(value) = value.filter(|_| element.writes_value_as_content()) {
            self.write_escaped(value, &mut unit);
        }
        if let Some(children) = children {
            self.write_html(*children, &mut unit);
            write(&mut unit, &format!("</{}>", element.as_str()));
        }
        for statement in unit {
            match statement {
                WriterStmt::Write(content) => write(out, &content),
                statement => out.push(statement),
            }
        }
    }

    /// Write the Html a decision tree selects from the arms. `parts` holds
    /// the name of the part of the subject each case variable bound so far
    /// stands for. A case variable that is not in `used` is not bound.
    fn write_decision(
        &mut self,
        decision: &Decision<IrBinder<FlatDataType>, FlatDataType>,
        arms: &'a [FlatMatchArm],
        used: &HashSet<CaseVar>,
        parts: &mut HashMap<CaseVar, ValueId>,
        out: &mut Vec<WriterStmt>,
    ) {
        let switch = match decision {
            Decision::Success(body) => {
                for binding in &body.bindings {
                    self.aliases
                        .insert(binding.binder.var, parts[&binding.source]);
                }
                self.write_block(&arms[body.value].body, out);
                return;
            }

            Decision::SwitchRecord { variable, case } => {
                let record = parts[&variable.id];
                let mut lets = Vec::new();
                self.take_apart_record(record, &case.bindings, used, parts, &mut lets);
                out.extend(lets.into_iter().map(WriterStmt::Let));
                return self.write_decision(&case.body, arms, used, parts, out);
            }

            Decision::SwitchTuple { variable, case } => {
                let tuple = parts[&variable.id];
                let mut lets = Vec::new();
                self.take_apart_tuple(tuple, &case.elements, used, parts, &mut lets);
                out.extend(lets.into_iter().map(WriterStmt::Let));
                return self.write_decision(&case.body, arms, used, parts, out);
            }

            Decision::SwitchBool {
                variable,
                true_case,
                false_case,
            } => {
                let mut true_body = Vec::new();
                self.write_decision(&true_case.body, arms, used, parts, &mut true_body);
                let mut false_body = Vec::new();
                self.write_decision(&false_case.body, arms, used, parts, &mut false_body);
                WriterSwitch::Bool {
                    subject: parts[&variable.id],
                    true_body,
                    false_body,
                }
            }

            Decision::SwitchOption {
                variable,
                some_case,
                none_case,
            } => {
                let some_arm_binding =
                    self.bind_part(some_case.var.id, &some_case.var.typ, used, parts);
                let mut some_arm_body = Vec::new();
                self.write_decision(&some_case.body, arms, used, parts, &mut some_arm_body);
                let mut none_arm_body = Vec::new();
                self.write_decision(&none_case.body, arms, used, parts, &mut none_arm_body);
                WriterSwitch::Option {
                    subject: parts[&variable.id],
                    some_arm_binding,
                    some_arm_body,
                    none_arm_body,
                }
            }

            Decision::SwitchEnum { variable, cases } => {
                let mut enum_arms = Vec::new();
                for case in cases {
                    let mut bindings = Vec::new();
                    for binding in &case.bindings {
                        if let Some(binder) =
                            self.bind_part(binding.var.id, &binding.var.typ, used, parts)
                        {
                            bindings.push((binding.field_name.clone(), binder));
                        }
                    }
                    let mut body = Vec::new();
                    self.write_decision(&case.body, arms, used, parts, &mut body);
                    enum_arms.push(WriterEnumMatchArm {
                        pattern: WriterEnumPattern::Variant {
                            type_name: case.type_name.clone(),
                            variant_name: case.variant_name.clone(),
                        },
                        bindings,
                        body,
                    });
                }
                WriterSwitch::Enum {
                    subject: parts[&variable.id],
                    arms: enum_arms,
                }
            }

            Decision::SwitchLiteral {
                variable,
                cases,
                fallback,
            } => {
                let mut literal_arms = Vec::new();
                for case in cases {
                    let mut body = Vec::new();
                    self.write_decision(&case.body, arms, used, parts, &mut body);
                    literal_arms.push((case.literal.clone(), body));
                }
                let mut fallback_body = Vec::new();
                self.write_decision(fallback, arms, used, parts, &mut fallback_body);
                WriterSwitch::Literal {
                    subject: parts[&variable.id],
                    arms: literal_arms,
                    fallback: fallback_body,
                }
            }
        };
        out.push(WriterStmt::Match(switch));
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::hop::typing::{ComparableType, NumericType, Ty};
    use crate::ir::flat_program_builder::{FlatProgramBuilder, Pat};
    use crate::ir::flat_program_generator::random_program;
    use crate::ir::flat_type::FlatType;
    use crate::ir::ir_parameter::IrParameter;
    use crate::ir::optimize_flat;
    use crate::session::Session;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    /// Prints the optimized program as Flat and as the Writer IR that Flat
    /// lowers to.
    fn check(source: &str, shell: Option<&DocumentShell>, expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let (flat, pages) = session.compile_flat(None, None);
        let flat = optimize_flat(flat);
        let before = flat.to_string();
        let shells = match shell {
            Some(shell) => pages
                .iter()
                .map(|page| (page.name.clone(), shell.clone()))
                .collect(),
            None => HashMap::new(),
        };
        let writer = flat_to_writer(flat, &pages, &shells).to_string();
        expected.assert_eq(&format!("-- flat --\n{before}\n-- writer --\n{writer}"));
    }

    /// Prints the optimized program as Flat and as the Writer IR that Flat
    /// lowers to, with a page for each entrypoint.
    fn check_program(program: FlatProgram, expected: Expect) {
        let pages = IrPage::for_entrypoints(&program);
        let flat = optimize_flat(program);
        let before = flat.to_string();
        let writer = flat_to_writer(flat, &pages, &HashMap::new()).to_string();
        expected.assert_eq(&format!("-- flat --\n{before}\n-- writer --\n{writer}"));
    }

    #[test]
    fn leaves_out_the_clicks_and_renders_each_state_as_its_initial_value() {
        check_program(
            FlatProgramBuilder::new()
                .function(
                    "Buttons",
                    [
                        ("n", Ty::Int),
                        (
                            "on_press",
                            Ty::mut_function([Ty::named("PointerEvent")], Ty::tuple([])),
                        ),
                    ],
                    Ty::Html,
                    |t| {
                        t.match_(t.lte(ComparableType::Int, t.param("n"), t.int(0)), |m| {
                            m.arm(Pat::True, |t, _| t.html_concat([]));
                            m.arm(Pat::False, |t, _| {
                                let label = t.escape(t.int_to_string(t.param("n")));
                                let button = t.element_on_click(
                                    "button",
                                    [],
                                    t.param("on_press"),
                                    Some(label),
                                );
                                let rest = t.sub(NumericType::Int, t.param("n"), t.int(1));
                                let rest = t.call("Buttons", [rest, t.param("on_press")]);
                                t.html_concat([button, rest])
                            });
                        })
                    },
                )
                .state_entrypoint("Test", [], |t| {
                    let count = t.state(t.int(0));
                    let n = t.tuple_index(count, 0);
                    let bump = t.event_handler(|t| {
                        let incr = t.lambda([FlatType::INT], |t, params| {
                            t.add(NumericType::Int, params[0], t.int(1))
                        });
                        t.apply(t.tuple_index(count, 1), [incr])
                    });
                    let buttons = t.call("Buttons", [t.int(2), bump]);
                    let shown = t.escape(t.int_to_string(n));
                    t.html_concat([shown, buttons])
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                fn Buttons@f0(
                  n@v0: Int,
                  on_press@v1: MutFn[PointerEvent, Tuple[]],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v12: Html = match v3 {
                    true => {
                      let v4: Html = concat()
                      v4
                    }
                    false => {
                      let v5: String = int_to_string(v0)
                      let v6: Html = escape(v5)
                      let v7: Html = element("button", {}, v6) on_click v1
                      let v8: Int = 1
                      let v9: Int = int_sub(v0, v8)
                      let v10: Html = f0(v9, v1)
                      let v11: Html = concat(v7, v10)
                      v11
                    }
                  }
                  v12
                }
                lambda l0[](
                  v17: Int,
                ) -> Int {
                  let v18: Int = 1
                  let v19: Int = int_add(v17, v18)
                  v19
                }
                mut lambda l1[
                  v23: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]],
                ](
                  v16: PointerEvent,
                ) -> Tuple[] {
                  let v20: Fn[Int, Int] = l0[]
                  let v21: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v23, 1)
                  let v22: Tuple[] = v21(v20)
                  v22
                }
                state entrypoint Test@e0() -> Html {
                  let v13: Int = 0
                  let v14: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v13)
                  let v15: Int = tuple_index(v14, 0)
                  let v24: MutFn[PointerEvent, Tuple[]] = l1[v14]
                  let v25: Int = 2
                  let v26: Html = f0(v25, v24)
                  let v27: String = int_to_string(v15)
                  let v28: Html = escape(v27)
                  let v29: Html = concat(v28, v26)
                  v29
                }

                -- writer --
                fn Buttons@f0(
                  n@v0: Int,
                  on_press@v1: Tuple[],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  match v3 {
                    true => {
                    }
                    false => {
                      let v5: String = int_to_string(v0)
                      let v8: Int = 1
                      let v9: Int = int_sub(v0, v8)
                      write("<button>")
                      write_string(v5)
                      write("</button>")
                      write_function f0(v9, v1)
                    }
                  }
                }
                page Test() {
                  let v13: Int = 0
                  let v30: Tuple[] = ()
                  let v14: Tuple[Int, Tuple[]] = (v13, v30)
                  let v15: Int = tuple_index(v14, 0)
                  let v24: Tuple[] = ()
                  let v25: Int = 2
                  let v27: String = int_to_string(v15)
                  write_string(v27)
                  write_function f0(v25, v24)
                }
            "#]],
        );
    }

    #[test]
    fn binds_a_closure_a_recursive_function_takes_and_writes_each_application() {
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
                -- flat --
                fn Countdown@f0(
                  n@v0: Int,
                  row@v1: Fn[Int, Html],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v10: Html = match v3 {
                    true => {
                      let v4: Html = concat()
                      v4
                    }
                    false => {
                      let v5: Html = v1(v0)
                      let v6: Int = 1
                      let v7: Int = int_sub(v0, v6)
                      let v8: Html = f0(v7, v1)
                      let v9: Html = concat(v5, v8)
                      v9
                    }
                  }
                  v10
                }
                lambda l0[
                  v17: String,
                ](
                  v12: Int,
                ) -> Html {
                  let v13: String = int_to_string(v12)
                  let v14: String = string_concat(v17, v13)
                  let v15: Html = escape(v14)
                  let v16: Html = element("li", {}, v15)
                  v16
                }
                entrypoint Test@e0(
                  prefix@v11: String,
                ) -> Html {
                  let v18: Fn[Int, Html] = l0[v11]
                  let v19: Int = 3
                  let v20: Html = f0(v19, v18)
                  let v21: Html = element("ul", {}, v20)
                  v21
                }

                -- writer --
                fn Countdown@f0(
                  n@v0: Int,
                  row@v1: Fn[Int, Html],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  match v3 {
                    true => {
                    }
                    false => {
                      let v6: Int = 1
                      let v7: Int = int_sub(v0, v6)
                      write_apply v1(v0)
                      write_function f0(v7, v1)
                    }
                  }
                }
                page Test(prefix@v11: String) {
                  let v18: Fn[Int, Html] = |v12: Int| {
                    let v13: String = int_to_string(v12)
                    write("<li>")
                    write_string(v11)
                    write_string(v13)
                    write("</li>")
                  }
                  let v19: Int = 3
                  write("<ul>")
                  write_function f0(v19, v18)
                  write("</ul>")
                }
            "#]],
        );
    }

    #[test]
    fn applies_a_closure_that_matches_on_a_name_it_captures() {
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
                -- flat --
                fn Sum@f0(
                  n@v0: Int,
                  scale@v1: Fn[Int, Int],
                ) -> Int {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v10: Int = match v3 {
                    true => {
                      let v4: Int = 0
                      v4
                    }
                    false => {
                      let v5: Int = v1(v0)
                      let v6: Int = 1
                      let v7: Int = int_sub(v0, v6)
                      let v8: Int = f0(v7, v1)
                      let v9: Int = int_add(v5, v8)
                      v9
                    }
                  }
                  v10
                }
                lambda l0[
                  v16: Bool,
                ](
                  v12: Int,
                ) -> Int {
                  let v15: Int = match v16 {
                    true => {
                      let v13: Int = 2
                      let v14: Int = int_mul(v12, v13)
                      v14
                    }
                    false => {
                      v12
                    }
                  }
                  v15
                }
                entrypoint Test@e0(
                  double@v11: Bool,
                ) -> Html {
                  let v17: Fn[Int, Int] = l0[v11]
                  let v18: Int = 3
                  let v19: Int = f0(v18, v17)
                  let v20: String = int_to_string(v19)
                  let v21: Html = escape(v20)
                  v21
                }

                -- writer --
                fn Sum@f0(
                  n@v0: Int,
                  scale@v1: Fn[Int, Int],
                ) -> Int {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v23: Int = match v3 {
                    true => {
                      let v4: Int = 0
                      v4
                    }
                    false => {
                      let v5: Int = v1(v0)
                      let v6: Int = 1
                      let v7: Int = int_sub(v0, v6)
                      let v8: Int = f0(v7, v1)
                      let v9: Int = int_add(v5, v8)
                      v9
                    }
                  }
                  v23
                }
                page Test(double@v11: Bool) {
                  let v17: Fn[Int, Int] = |v12: Int| {
                    let v22: Int = match v11 {
                      true => {
                        let v13: Int = 2
                        let v14: Int = int_mul(v12, v13)
                        v14
                      }
                      false => {
                        v12
                      }
                    }
                    v22
                  }
                  let v18: Int = 3
                  let v19: Int = f0(v18, v17)
                  let v20: String = int_to_string(v19)
                  write_string(v20)
                }
            "#]],
        );
    }

    #[test]
    fn passes_the_html_a_closure_takes_as_a_closure() {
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
                -- flat --
                fn Wrap@f0(
                  n@v0: Int,
                  wrap@v1: Fn[Html, Html],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v9: Html = match v3 {
                    true => {
                      let v4: Html = text("x")
                      v4
                    }
                    false => {
                      let v5: Int = 1
                      let v6: Int = int_sub(v0, v5)
                      let v7: Html = f0(v6, v1)
                      let v8: Html = v1(v7)
                      v8
                    }
                  }
                  v9
                }
                lambda l0[](
                  v10: Html,
                ) -> Html {
                  let v11: Html = element("b", {}, v10)
                  v11
                }
                entrypoint Test@e0() -> Html {
                  let v12: Fn[Html, Html] = l0[]
                  let v13: Int = 2
                  let v14: Html = f0(v13, v12)
                  v14
                }

                -- writer --
                fn Wrap@f0(
                  n@v0: Int,
                  wrap@v1: Fn[Fn[Html], Html],
                ) -> Html {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  match v3 {
                    true => {
                      write("x")
                    }
                    false => {
                      let v5: Int = 1
                      let v6: Int = int_sub(v0, v5)
                      let v15: Fn[Html] = || {
                        write_function f0(v6, v1)
                      }
                      write_apply v1(v15)
                    }
                  }
                }
                page Test() {
                  let v12: Fn[Fn[Html], Html] = |v10: Fn[Html]| {
                    write("<b>")
                    write_apply v10()
                    write("</b>")
                  }
                  let v13: Int = 2
                  write_function f0(v13, v12)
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
                -- flat --
                fn Count@f0(
                  n@v0: Int,
                  row@v1: Fn[Int, Html],
                ) -> Int {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v10: Int = match v3 {
                    true => {
                      let v4: Int = 0
                      v4
                    }
                    false => {
                      let v5: Int = 1
                      let v6: Int = int_sub(v0, v5)
                      let v7: Int = f0(v6, v1)
                      let v8: Int = 1
                      let v9: Int = int_add(v8, v7)
                      v9
                    }
                  }
                  v10
                }
                lambda l0[](
                  v12: Int,
                ) -> Html {
                  let v13: String = int_to_string(v12)
                  let v14: Html = escape(v13)
                  v14
                }
                entrypoint Test@e0(
                  show@v11: Bool,
                ) -> Html {
                  let v19: Int = match v11 {
                    true => {
                      let v15: Fn[Int, Html] = l0[]
                      let v16: Int = 3
                      let v17: Int = f0(v16, v15)
                      v17
                    }
                    false => {
                      let v18: Int = 0
                      v18
                    }
                  }
                  let v20: String = int_to_string(v19)
                  let v21: Html = escape(v20)
                  v21
                }

                -- writer --
                fn Count@f0(
                  n@v0: Int,
                  row@v1: Fn[Int, Html],
                ) -> Int {
                  let v2: Int = 0
                  let v3: Bool = int_lt_eq(v0, v2)
                  let v23: Int = match v3 {
                    true => {
                      let v4: Int = 0
                      v4
                    }
                    false => {
                      let v5: Int = 1
                      let v6: Int = int_sub(v0, v5)
                      let v7: Int = f0(v6, v1)
                      let v8: Int = 1
                      let v9: Int = int_add(v8, v7)
                      v9
                    }
                  }
                  v23
                }
                page Test(show@v11: Bool) {
                  let v22: Int = match v11 {
                    true => {
                      let v15: Fn[Int, Html] = |v12: Int| {
                        let v13: String = int_to_string(v12)
                        write_string(v13)
                      }
                      let v16: Int = 3
                      let v17: Int = f0(v16, v15)
                      v17
                    }
                    false => {
                      let v18: Int = 0
                      v18
                    }
                  }
                  let v20: String = int_to_string(v22)
                  write_string(v20)
                }
            "#]],
        );
    }

    #[test]
    fn writes_the_head_and_the_body_into_the_shell() {
        check(
            indoc! {r#"
                page Test(title: String) {
                  fn head() -> Html {
                    <title text={title}/>
                  }
                  fn body() -> Html {
                    <h1>{title}</h1>
                  }
                }
            "#},
            Some(&DocumentShell::new(None, None, None)),
            expect![[r#"
                -- flat --
                entrypoint head@e0(
                  title@v0: String,
                ) -> Html {
                  let v1: Html = escape(v0)
                  let v2: Html = element("title", {}, v1)
                  v2
                }
                entrypoint body@e1(
                  title@v3: String,
                ) -> Html {
                  let v4: Html = escape(v3)
                  let v6: Html = element("h1", {}, v4)
                  v6
                }

                -- writer --
                page Test(title@v3: String) {
                  write("<!doctype html>\n<html>\n<head>\n<meta charset=\"utf-8\">\n<meta content=\"width=device-width, initial-scale=1\" name=\"viewport\">\n")
                  write("<title>")
                  write_string(v3)
                  write("</title>")
                  write("</head>\n<body><h1>")
                  write_string(v3)
                  write("</h1>")
                  write("</body></html>")
                }
            "#]],
        );
    }

    #[test]
    fn writes_constant_attributes_with_their_element_and_switches_on_a_dynamic_presence() {
        check(
            indoc! {r#"
                page Test(id: String, flag: Bool) {
                  fn body() -> Html {
                    <div class="a<b" id={id}>
                      <input disabled={true} required={false} readonly={flag}/>
                    </div>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  id@v0: String,
                  flag@v1: Bool,
                ) -> Html {
                  let v5: Html = element("input", {disabled, readonly: v1})
                  let v7: Html = element("div", {class: "a<b", id: v0}, v5)
                  v7
                }

                -- writer --
                page Test(id@v0: String, flag@v1: Bool) {
                  write("<div class=\"a&lt;b\" id=\"")
                  write_string(v0)
                  write("\"><input disabled")
                  match v1 {
                    true => {
                      write(" readonly")
                    }
                    false => {
                    }
                  }
                  write("></div>")
                }
            "#]],
        );
    }

    #[test]
    fn writes_the_checked_of_an_input_after_its_value() {
        check(
            indoc! {r#"
                page Test(text: String, done: Bool) {
                  fn body() -> Html {
                    <>
                      <input type="checkbox" checked={done} value={text}/>
                      <input checked={true}/>
                      <input checked={false}/>
                    </>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  text@v0: String,
                  done@v1: Bool,
                ) -> Html {
                  let v3: Html = element("input", {type: "checkbox"}) value v0 checked v1
                  let v4: Bool = true
                  let v5: Html = element("input", {}) checked v4
                  let v6: Bool = false
                  let v7: Html = element("input", {}) checked v6
                  let v8: Html = concat(v3, v5, v7)
                  v8
                }

                -- writer --
                page Test(text@v0: String, done@v1: Bool) {
                  let v4: Bool = true
                  let v6: Bool = false
                  write("<input type=\"checkbox\" value=\"")
                  write_string(v0)
                  write("\"")
                  match v1 {
                    true => {
                      write(" checked")
                    }
                    false => {
                    }
                  }
                  write("><input")
                  match v4 {
                    true => {
                      write(" checked")
                    }
                    false => {
                    }
                  }
                  write("><input")
                  match v6 {
                    true => {
                      write(" checked")
                    }
                    false => {
                    }
                  }
                  write(">")
                }
            "#]],
        );
    }

    #[test]
    fn writes_the_value_of_an_input_after_its_attributes() {
        check(
            indoc! {r#"
                page Test(text: String) {
                  fn body() -> Html {
                    <>
                      <input class="a" value={text}/>
                      <input value="B"/>
                    </>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  text@v0: String,
                ) -> Html {
                  let v2: Html = element("input", {class: "a"}) value v0
                  let v3: String = "B"
                  let v4: Html = element("input", {}) value v3
                  let v5: Html = concat(v2, v4)
                  v5
                }

                -- writer --
                page Test(text@v0: String) {
                  write("<input class=\"a\" value=\"")
                  write_string(v0)
                  write("\"><input value=\"B\">")
                }
            "#]],
        );
    }

    #[test]
    fn writes_a_loop_apart_from_the_writes_around_it() {
        check(
            indoc! {r#"
                page Test(items: Array[String]) {
                  fn body() -> Html {
                    <ul>
                      before
                      {for item in items { <li>{item}</li> }}
                      after
                    </ul>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  items@v0: Array[String],
                ) -> Html {
                  let v1: Html = text("before")
                  let v6: Html = for v2: String in v0 {
                    let v3: Html = escape(v2)
                    let v5: Html = element("li", {}, v3)
                    v5
                  }
                  let v7: Html = text("after")
                  let v8: Html = concat(v1, v6, v7)
                  let v9: Html = element("ul", {}, v8)
                  v9
                }

                -- writer --
                page Test(items@v0: Array[String]) {
                  write("<ul>before")
                  for v2: String in v0 {
                    write("<li>")
                    write_string(v2)
                    write("</li>")
                  }
                  write("after</ul>")
                }
            "#]],
        );
    }

    #[test]
    fn writes_the_elements_of_a_fragment_in_order() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <>
                      <p>Hello</p>
                      <p>World</p>
                    </>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0() -> Html {
                  let v0: Html = text("Hello")
                  let v2: Html = element("p", {}, v0)
                  let v3: Html = text("World")
                  let v5: Html = element("p", {}, v3)
                  let v6: Html = concat(v2, v5)
                  v6
                }

                -- writer --
                page Test() {
                  write("<p>Hello</p><p>World</p>")
                }
            "#]],
        );
    }

    #[test]
    fn merges_adjacent_writes_while_they_stay_below_the_limit() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <p>
                      aaaaaaaaaaaaaaaaaaaaaaaaa
                      <b>bbbbbbbbbbbbbbbbbbbbbbbbb</b>
                      ccccccccccccccccccccccccc
                    </p>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0() -> Html {
                  let v0: Html = text("aaaaaaaaaaaaaaaaaaaaaaaaa")
                  let v1: Html = text("bbbbbbbbbbbbbbbbbbbbbbbbb")
                  let v3: Html = element("b", {}, v1)
                  let v4: Html = text("ccccccccccccccccccccccccc")
                  let v5: Html = concat(v0, v3, v4)
                  let v6: Html = element("p", {}, v5)
                  v6
                }

                -- writer --
                page Test() {
                  write("<p>aaaaaaaaaaaaaaaaaaaaaaaaa")
                  write("<b>bbbbbbbbbbbbbbbbbbbbbbbbb</b>ccccccccccccccccccccccccc")
                  write("</p>")
                }
            "#]],
        );
    }

    #[test]
    fn escapes_the_constant_parts_of_a_concat_now() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  fn body() -> Html {
                    <p title={"a<".concat(name).concat(">b")}></p>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: String = "a<"
                  let v3: String = ">b"
                  let v4: String = string_concat(v1, v0, v3)
                  let v5: Html = concat()
                  let v6: Html = element("p", {title: v4}, v5)
                  v6
                }

                -- writer --
                page Test(name@v0: String) {
                  write("<p title=\"a&lt;")
                  write_string(v0)
                  write("&gt;b\"></p>")
                }
            "#]],
        );
    }

    #[test]
    fn switches_on_each_part_of_a_tuple_and_writes_an_arm_at_every_leaf_that_selects_it() {
        check(
            indoc! {r#"
                page Test(signed_in: Bool, nickname: Option[String]) {
                  fn body() -> Html {
                    match (signed_in, nickname) {
                      (true, Some(name)) => <p class="member">{name}</p>,
                      _ => <p>guest</p>,
                    }
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  signed_in@v0: Bool,
                  nickname@v1: Option[String],
                ) -> Html {
                  let v2: Tuple[Bool, Option[String]] = (v0, v1)
                  let v11: Html = match v2 {
                    (true, Some(v3: String)) => {
                      let v5: Html = escape(v3)
                      let v7: Html = element("p", {class: "member"}, v5)
                      v7
                    }
                    _ => {
                      let v8: Html = text("guest")
                      let v10: Html = element("p", {}, v8)
                      v10
                    }
                  }
                  v11
                }

                -- writer --
                page Test(signed_in@v0: Bool, nickname@v1: Option[String]) {
                  match v1 {
                    Some(v12: String) => {
                      match v0 {
                        true => {
                          write("<p class=\"member\">")
                          write_string(v12)
                          write("</p>")
                        }
                        false => {
                          write("<p>guest</p>")
                        }
                      }
                    }
                    None => {
                      write("<p>guest</p>")
                    }
                  }
                }
            "#]],
        );
    }

    /// Each entrypoint is lowered as a page. The lowering also finds no
    /// Html held in a value, whether the program is optimized or not.
    #[test]
    fn fuzz_random_programs_lower_to_writer_binding_every_name_once() {
        arbtest::arbtest(|u| {
            let program = random_program(u);
            let pages = IrPage::for_entrypoints(&program);
            for flat in [program.clone(), optimize_flat(program)] {
                let writer = flat_to_writer(flat, &pages, &HashMap::new());
                assert_eq!(name_bound_twice(&writer), None, "bound twice in\n{writer}");
            }
            Ok(())
        });
    }

    /// A name the program binds more than once, if there is one.
    fn name_bound_twice(program: &WriterProgram) -> Option<ValueId> {
        let mut names = BoundNames::default();
        for page in &program.pages {
            names.parameters(&page.parameters);
            names.stmts(&page.body);
        }
        for function in &program.functions {
            names.parameters(&function.parameters);
            match &function.body {
                WriterFunctionBody::Writes(stmts) => names.stmts(stmts),
                WriterFunctionBody::Returns(block) => names.value_block(block),
            }
        }
        names.twice
    }

    /// The names bound so far, and the first of them bound twice.
    #[derive(Default)]
    struct BoundNames {
        bound: HashSet<ValueId>,
        twice: Option<ValueId>,
    }

    impl BoundNames {
        fn bind(&mut self, name: ValueId) {
            if !self.bound.insert(name) && self.twice.is_none() {
                self.twice = Some(name);
            }
        }

        fn binder(&mut self, binder: &IrBinder<WriterType>) {
            self.bind(binder.var);
        }

        fn parameters(&mut self, parameters: &[IrParameter<WriterType>]) {
            for parameter in parameters {
                self.bind(parameter.binder.var);
            }
        }

        fn stmts(&mut self, stmts: &[WriterStmt]) {
            for stmt in stmts {
                match stmt {
                    WriterStmt::Let(let_) => self.let_(let_),
                    WriterStmt::Write(_)
                    | WriterStmt::WriteString(_)
                    | WriterStmt::WriteEncodedString(_)
                    | WriterStmt::WriteEncodedFloat(_)
                    | WriterStmt::WriteFunction(..)
                    | WriterStmt::WriteApply(..) => {}
                    WriterStmt::HtmlFor(WriterFor { var, body, .. }) => {
                        if let Some(var) = var {
                            self.binder(var);
                        }
                        self.stmts(body);
                    }
                    WriterStmt::Match(switch) => {
                        self.switch(switch, |names, body| names.stmts(body));
                    }
                }
            }
        }

        fn value_block(&mut self, block: &WriterBlock) {
            for let_ in &block.bindings {
                self.let_(let_);
            }
        }

        fn let_(&mut self, let_: &IrBinding<WriterType, WriterOp>) {
            self.bind(let_.binder.var);
            match &let_.op {
                WriterOp::Data(_) | WriterOp::Call(..) | WriterOp::Apply(..) => {}
                WriterOp::Match(switch) => self.switch(switch, Self::value_block),
                WriterOp::ArrayLoop(loop_) => {
                    self.binder(&loop_.var);
                    self.value_block(&loop_.body);
                }
                WriterOp::ArrayFold(fold) => {
                    self.binder(&fold.acc);
                    self.binder(&fold.var);
                    self.value_block(&fold.body);
                }
                WriterOp::Lambda(lambda) => {
                    for param in &lambda.parameters {
                        self.bind(param.var);
                    }
                    match &lambda.body {
                        WriterFunctionBody::Writes(stmts) => self.stmts(stmts),
                        WriterFunctionBody::Returns(block) => self.value_block(block),
                    }
                }
            }
        }

        fn switch<Body>(&mut self, switch: &WriterSwitch<Body>, body: fn(&mut Self, &Body)) {
            match switch {
                WriterSwitch::Enum { arms, .. } => {
                    for arm in arms {
                        for (_, binder) in &arm.bindings {
                            self.binder(binder);
                        }
                        body(self, &arm.body);
                    }
                }
                WriterSwitch::Bool {
                    true_body,
                    false_body,
                    ..
                } => {
                    body(self, true_body);
                    body(self, false_body);
                }
                WriterSwitch::Option {
                    some_arm_binding,
                    some_arm_body,
                    none_arm_body,
                    ..
                } => {
                    if let Some(binder) = some_arm_binding {
                        self.binder(binder);
                    }
                    body(self, some_arm_body);
                    body(self, none_arm_body);
                }
                WriterSwitch::Literal { arms, fallback, .. } => {
                    for (_, arm) in arms {
                        body(self, arm);
                    }
                    body(self, fallback);
                }
            }
        }
    }

    #[test]
    fn binds_fresh_names_in_each_copy_of_an_arm_that_several_leaves_select() {
        check(
            indoc! {r#"
                page Test(signed_in: Bool, nickname: Option[String], count: Int) {
                  fn body() -> Html {
                    <div>
                      <p>
                        {match (signed_in, nickname) {
                          (true, Some(name)) => name,
                          _ => count.to_string(),
                        }}
                      </p>
                      {match (signed_in, nickname) {
                        (true, Some(name)) => <p>{name}</p>,
                        _ => <p>{count.to_string()}{for i in 1..=count { <b>{i.to_string()}</b> }}</p>,
                      }}
                    </div>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  signed_in@v0: Bool,
                  nickname@v1: Option[String],
                  count@v2: Int,
                ) -> Html {
                  let v3: Tuple[Bool, Option[String]] = (v0, v1)
                  let v6: String = match v3 {
                    (true, Some(v4: String)) => {
                      v4
                    }
                    _ => {
                      let v5: String = int_to_string(v2)
                      v5
                    }
                  }
                  let v7: Html = escape(v6)
                  let v9: Html = element("p", {}, v7)
                  let v10: Tuple[Bool, Option[String]] = (v0, v1)
                  let v27: Html = match v10 {
                    (true, Some(v11: String)) => {
                      let v12: Html = escape(v11)
                      let v14: Html = element("p", {}, v12)
                      v14
                    }
                    _ => {
                      let v15: String = int_to_string(v2)
                      let v16: Html = escape(v15)
                      let v17: Int = 1
                      let v18: Array[Int] = array_from_range_inclusive(v17, v2)
                      let v24: Html = for v19: Int in v18 {
                        let v20: String = int_to_string(v19)
                        let v21: Html = escape(v20)
                        let v23: Html = element("b", {}, v21)
                        v23
                      }
                      let v25: Html = concat(v16, v24)
                      let v26: Html = element("p", {}, v25)
                      v26
                    }
                  }
                  let v28: Html = concat(v9, v27)
                  let v29: Html = element("div", {}, v28)
                  v29
                }

                -- writer --
                page Test(signed_in@v0: Bool, nickname@v1: Option[String], count@v2: Int) {
                  let v33: String = match v1 {
                    Some(v30: String) => {
                      let v31: String = match v0 {
                        true => {
                          v30
                        }
                        false => {
                          let v5: String = int_to_string(v2)
                          v5
                        }
                      }
                      v31
                    }
                    None => {
                      let v32: String = int_to_string(v2)
                      v32
                    }
                  }
                  write("<div><p>")
                  write_string(v33)
                  write("</p>")
                  match v1 {
                    Some(v34: String) => {
                      match v0 {
                        true => {
                          write("<p>")
                          write_string(v34)
                          write("</p>")
                        }
                        false => {
                          let v15: String = int_to_string(v2)
                          let v17: Int = 1
                          let v18: Array[Int] = array_from_range_inclusive(v17, v2)
                          write("<p>")
                          write_string(v15)
                          for v19: Int in v18 {
                            let v20: String = int_to_string(v19)
                            write("<b>")
                            write_string(v20)
                            write("</b>")
                          }
                          write("</p>")
                        }
                      }
                    }
                    None => {
                      let v35: String = int_to_string(v2)
                      let v36: Int = 1
                      let v37: Array[Int] = array_from_range_inclusive(v36, v2)
                      write("<p>")
                      write_string(v35)
                      for v38: Int in v37 {
                        let v39: String = int_to_string(v38)
                        write("<b>")
                        write_string(v39)
                        write("</b>")
                      }
                      write("</p>")
                    }
                  }
                  write("</div>")
                }
            "#]],
        );
    }

    #[test]
    fn binds_the_fields_of_a_variant_and_takes_apart_a_record() {
        check(
            indoc! {r#"
                record User {
                  name: String,
                  admin: Bool,
                }

                enum Session {
                  Guest,
                  SignedIn {user: User},
                }

                page Test(session: Session) {
                  fn body() -> Html {
                    match session {
                      Session::SignedIn {user: User {name, admin: true}} => <b>{name}</b>,
                      Session::SignedIn {user: User {name, admin: false}} => <i>{name}</i>,
                      Session::Guest => <p>guest</p>,
                    }
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  session@v0: Session,
                ) -> Html {
                  let v12: Html = match v0 {
                    Session::SignedIn {user: User {name@v1: String, admin: true}} => {
                      let v2: Html = escape(v1)
                      let v4: Html = element("b", {}, v2)
                      v4
                    }
                    Session::SignedIn {user: User {name@v5: String, admin: false}} => {
                      let v6: Html = escape(v5)
                      let v8: Html = element("i", {}, v6)
                      v8
                    }
                    Session::Guest => {
                      let v9: Html = text("guest")
                      let v11: Html = element("p", {}, v9)
                      v11
                    }
                  }
                  v12
                }

                -- writer --
                page Test(session@v0: Session) {
                  match v0 {
                    Session::Guest => {
                      write("<p>guest</p>")
                    }
                    Session::SignedIn {user@v13: User} => {
                      let v14: String = v13.name
                      let v15: Bool = v13.admin
                      match v15 {
                        true => {
                          write("<b>")
                          write_string(v14)
                          write("</b>")
                        }
                        false => {
                          write("<i>")
                          write_string(v14)
                          write("</i>")
                        }
                      }
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn compiles_a_value_match_to_switches_that_produce_the_value() {
        check(
            indoc! {r#"
                page Test(count: Option[Int], exact: Bool) {
                  fn body() -> Html {
                    <p>
                      {match (count, exact) {
                        (Some(n), true) => n.to_string(),
                        (Some(_), false) => "some",
                        (None, _) => "none",
                      }}
                    </p>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                entrypoint body@e0(
                  count@v0: Option[Int],
                  exact@v1: Bool,
                ) -> Html {
                  let v2: Tuple[Option[Int], Bool] = (v0, v1)
                  let v7: String = match v2 {
                    (Some(v3: Int), true) => {
                      let v4: String = int_to_string(v3)
                      v4
                    }
                    (Some(_), false) => {
                      let v5: String = "some"
                      v5
                    }
                    (None, _) => {
                      let v6: String = "none"
                      v6
                    }
                  }
                  let v8: Html = escape(v7)
                  let v10: Html = element("p", {}, v8)
                  v10
                }

                -- writer --
                page Test(count@v0: Option[Int], exact@v1: Bool) {
                  let v13: String = match v0 {
                    Some(v11: Int) => {
                      let v12: String = match v1 {
                        true => {
                          let v4: String = int_to_string(v11)
                          v4
                        }
                        false => {
                          let v5: String = "some"
                          v5
                        }
                      }
                      v12
                    }
                    None => {
                      let v6: String = "none"
                      v6
                    }
                  }
                  write("<p>")
                  write_string(v13)
                  write("</p>")
                }
            "#]],
        );
    }

    #[test]
    fn passes_markup_to_a_recursive_function_as_a_closure_and_passes_it_on() {
        check(
            indoc! {r#"
                fn Nest(depth: Int, children: Html) -> Html {
                  match 0 < depth {
                    true => <div><Nest depth={depth - 1}>{children}</Nest></div>,
                    false => children,
                  }
                }

                page Test(name: String) {
                  fn body() -> Html {
                    <Nest depth={2}><b>{name}</b></Nest>
                  }
                }
            "#},
            None,
            expect![[r#"
                -- flat --
                fn Nest@f0(
                  depth@v7: Int,
                  children@v8: Html,
                ) -> Html {
                  let v9: Int = 0
                  let v10: Bool = int_lt(v9, v7)
                  let v17: Html = match v10 {
                    true => {
                      let v11: Int = 1
                      let v12: Int = int_sub(v7, v11)
                      let v14: Html = f0(v12, v8)
                      let v16: Html = element("div", {}, v14)
                      v16
                    }
                    false => {
                      v8
                    }
                  }
                  v17
                }
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: Int = 2
                  let v2: Html = escape(v0)
                  let v4: Html = element("b", {}, v2)
                  let v6: Html = f0(v1, v4)
                  v6
                }

                -- writer --
                fn Nest@f0(
                  depth@v7: Int,
                  children@v8: Fn[Html],
                ) -> Html {
                  let v9: Int = 0
                  let v10: Bool = int_lt(v9, v7)
                  match v10 {
                    true => {
                      let v11: Int = 1
                      let v12: Int = int_sub(v7, v11)
                      write("<div>")
                      write_function f0(v12, v8)
                      write("</div>")
                    }
                    false => {
                      write_apply v8()
                    }
                  }
                }
                page Test(name@v0: String) {
                  let v1: Int = 2
                  let v18: Fn[Html] = || {
                    write("<b>")
                    write_string(v0)
                    write("</b>")
                  }
                  write_function f0(v1, v18)
                }
            "#]],
        );
    }

    #[test]
    fn writes_html_read_in_two_arms_once_in_each() {
        check_program(
            FlatProgramBuilder::new()
                .entrypoint(
                    "Greeting",
                    [("name", Ty::option(Ty::String)), ("formal", Ty::Bool)],
                    |t| {
                        let greeting = t.match_(t.param("name"), |m| {
                            m.arm(Pat::some(Pat::bind("n")), |t, arm| {
                                t.element("b", [], Some(t.escape(arm.binding("n"))))
                            });
                            m.arm(Pat::None, |t, _| t.text("anonymous"));
                        });
                        t.match_(t.param("formal"), |m| {
                            m.arm(Pat::True, |t, _| t.element("p", [], Some(greeting)));
                            m.arm(Pat::False, |t, _| t.element("i", [], Some(greeting)));
                        })
                    },
                )
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Greeting@e0(
                  name@v0: Option[String],
                  formal@v1: Bool,
                ) -> Html {
                  let v6: Html = match v0 {
                    Some(v2: String) => {
                      let v3: Html = escape(v2)
                      let v4: Html = element("b", {}, v3)
                      v4
                    }
                    None => {
                      let v5: Html = text("anonymous")
                      v5
                    }
                  }
                  let v9: Html = match v1 {
                    true => {
                      let v7: Html = element("p", {}, v6)
                      v7
                    }
                    false => {
                      let v8: Html = element("i", {}, v6)
                      v8
                    }
                  }
                  v9
                }

                -- writer --
                page Greeting(name@v0: Option[String], formal@v1: Bool) {
                  match v1 {
                    true => {
                      write("<p>")
                      match v0 {
                        Some(v10: String) => {
                          write("<b>")
                          write_string(v10)
                          write("</b>")
                        }
                        None => {
                          write("anonymous")
                        }
                      }
                      write("</p>")
                    }
                    false => {
                      write("<i>")
                      match v0 {
                        Some(v11: String) => {
                          write("<b>")
                          write_string(v11)
                          write("</b>")
                        }
                        None => {
                          write("anonymous")
                        }
                      }
                      write("</i>")
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn keeps_a_value_outside_the_loop_that_writes_it_and_drops_html_nothing_reads() {
        check_program(
            FlatProgramBuilder::new()
                .entrypoint(
                    "Items",
                    [("items", Ty::array(Ty::String)), ("n", Ty::Int)],
                    |t| {
                        let _unused = t.text("never");
                        let data_x =
                            t.int_to_string(t.add(NumericType::Int, t.param("n"), t.int(1)));
                        t.element(
                            "ul",
                            [],
                            Some(t.html_for(t.param("items"), |t, _| {
                                t.element("li", [t.attr_value("data-x", data_x)], Some(t.text("x")))
                            })),
                        )
                    },
                )
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Items@e0(
                  items@v0: Array[String],
                  n@v1: Int,
                ) -> Html {
                  let v3: Int = 1
                  let v4: Int = int_add(v1, v3)
                  let v5: String = int_to_string(v4)
                  let v9: Html = for _ in v0 {
                    let v7: Html = text("x")
                    let v8: Html = element("li", {data-x: v5}, v7)
                    v8
                  }
                  let v10: Html = element("ul", {}, v9)
                  v10
                }

                -- writer --
                page Items(items@v0: Array[String], n@v1: Int) {
                  let v3: Int = 1
                  let v4: Int = int_add(v1, v3)
                  let v5: String = int_to_string(v4)
                  write("<ul>")
                  for _ in v0 {
                    write("<li data-x=\"")
                    write_string(v5)
                    write("\">x</li>")
                  }
                  write("</ul>")
                }
            "#]],
        );
    }

    #[test]
    fn writes_the_children_of_inlined_calls_in_place() {
        check_program(
            FlatProgramBuilder::new()
                .function("Badge", [("label", Ty::String)], Ty::Html, |t| {
                    t.element("span", [], Some(t.escape(t.param("label"))))
                })
                .function("Wrap", [("content", Ty::Html)], Ty::Html, |t| {
                    t.element("div", [], Some(t.param("content")))
                })
                .entrypoint("Test", [("label", Ty::String)], |t| {
                    t.call(
                        "Wrap",
                        [t.html_concat(vec![
                            t.call("Badge", vec![t.param("label")]),
                            t.element("b", vec![], Some(t.html_concat(vec![]))),
                        ])],
                    )
                })
                .build()
                .unwrap(),
            expect![[r#"
                -- flat --
                entrypoint Test@e0(
                  label@v5: String,
                ) -> Html {
                  let v11: Html = escape(v5)
                  let v12: Html = element("span", {}, v11)
                  let v7: Html = concat()
                  let v8: Html = element("b", {}, v7)
                  let v9: Html = concat(v12, v8)
                  let v13: Html = element("div", {}, v9)
                  v13
                }

                -- writer --
                page Test(label@v5: String) {
                  write("<div><span>")
                  write_string(v5)
                  write("</span><b></b></div>")
                }
            "#]],
        );
    }
}
