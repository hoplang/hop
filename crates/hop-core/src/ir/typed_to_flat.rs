use std::sync::Arc;

use crate::asset_path_rewriter::AssetPathRewriter;
use crate::document::CheapString;
use crate::document_id::DocumentId;
use crate::hop::typing::{
    CallArg, Constructor, DataType, Pattern, PatternField, RecordField, ResolvedType, Type,
    TypeHead, TypeRegistry, TypedAttribute, TypedExpr, TypedFunctionDeclaration,
    TypedPageDeclaration, TypedPageMember, TypedParameter, TypedPattern, TypedRecordUpdateField,
    TypedStatement,
};
use crate::html::HtmlElementKind;
use crate::ir::assertion_id::AssertionId;
use crate::ir::entrypoint_id::EntrypointId;
use crate::ir::flat_html_element::{FlatAttribute, FlatHtmlElement};
use crate::ir::flat_program::{
    ArrayLoopKind, FlatArrayFold, FlatArrayLoop, FlatBinding, FlatBlock, FlatEntrypoint, FlatFor,
    FlatFunction, FlatLambda, FlatMatch, FlatMatchArm, FlatOp, FlatOptionMap, FlatPattern,
    FlatProgram, OptionMapKind,
};
use crate::ir::flat_transform;
use crate::ir::flat_type::{FlatDataType, FlatSignature, FlatType, IrModifier};
use crate::ir::flat_type_declarations::{
    FlatEnum, FlatField, FlatRecord, FlatTypeDeclarations, FlatVariant,
};
use crate::ir::flat_typecheck;
use crate::ir::function_id::{FunctionId, FunctionIdCounter};
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_block::IrBlock;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::ir_function::IrFunction;
use crate::ir::lambda_id::LambdaIdCounter;
use crate::ir::value_id::{ValueId, ValueIdCounter};
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::collections::HashMap;

use super::ir_page::IrPage;
use super::ir_parameter::IrParameter;
use super::ir_test::{IrAssertion, IrTest, IrTests};

/// Compile the pages, the tests and the functions they reach.
///
/// Flat has no pages. A page compiles to an entrypoint for its head, if
/// it has one, and one for its body, and the pages that point at them are
/// returned beside the program.
///
/// Flat has no tests either. A test is a function without parameters that
/// tests, and the tests that point at the functions of `tests` are returned
/// beside the program. An assertion compiles to an AssertEq that points at
/// where it is written, which is returned with the tests. An `assert!`
/// compiles to an AssertEq of its condition and true.
///
/// Each expression that computes a value becomes one binding with a fresh
/// name, in evaluation order. A let binds nothing, its variable is the name
/// of its value. Any other variable, a parameter, a loop variable or a
/// binding of a pattern, is bound to a fresh name of its own. A reference to
/// a variable is its name.
///
/// A rest parameter is resolved at compile time. A call supplies attributes
/// to the rest of its callee, and the callee is compiled once for each
/// distinct list of attributes it is called with, with a parameter for each
/// of them in place of the rest. So a function with a rest is compiled once
/// per such list, a function without one at most once, and a function no
/// page reaches not at all.
///
/// A lambda compiles to a declaration of its own, which reads each name
/// bound outside its body through a capture, and to a Lambda that binds a
/// closure of it over those names. An application of a variable compiles to
/// an Apply of its name.
///
/// Html is never part of another type, and only what returns Html takes
/// it, so Html is bound only in blocks that give Html.
pub fn typed_to_flat(
    pages: Vec<TypedPageDeclaration>,
    tests: &[(&DocumentId, &FunctionName)],
    source_functions: &[(&DocumentId, &TypedFunctionDeclaration)],
    registry: &TypeRegistry,
    asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
) -> (FlatProgram, Vec<IrPage>, IrTests) {
    let mut value_ids = ValueIdCounter::new();
    let mut function_ids = FunctionIdCounter::new();

    // Each declaration with its position, since the program keeps the
    // functions in declaration order.
    let source: HashMap<
        (DocumentId, Option<TypeHead>, FunctionName),
        (usize, &TypedFunctionDeclaration),
    > = source_functions
        .iter()
        .enumerate()
        .map(|(index, (module, decl))| {
            (
                ((*module).clone(), decl.owner.clone(), decl.name.clone()),
                (index, *decl),
            )
        })
        .collect();

    let mut compiler = Compiler::new(
        &mut value_ids,
        &mut function_ids,
        registry,
        asset_path_rewriter,
    );

    let pages: Vec<CompiledPage> = pages
        .into_iter()
        .map(|page| compiler.compile_page_decl(page))
        .collect();

    let tests: Vec<IrTest> = tests
        .iter()
        .map(|&(module, name)| {
            let function = compiler.function_id_counter.next();
            compiler.specializations.push(Specialization {
                module: module.clone(),
                owner: None,
                name: name.clone(),
                type_args: Vec::new(),
                shape: Vec::new(),
                id: function,
            });
            IrTest {
                module: module.clone(),
                name: name.clone(),
                function,
            }
        })
        .collect();

    // Compiling a body requests the specializations it calls, so this runs
    // until every request is compiled.
    let mut functions: Vec<(usize, FlatFunction)> = Vec::new();
    let mut next = 0;
    while let Some(request) = compiler.specializations.get(next).cloned() {
        let (index, decl) = source[&(request.module, request.owner, request.name.clone())];
        let function = IrFunction::new(request.id, request.name);
        let function =
            compiler.compile_function_decl(decl, request.type_args, request.shape, function);
        functions.push((index, function));
        next += 1;
    }
    functions.sort_by_key(|(index, _)| *index);
    let mut functions: Vec<FlatFunction> = functions.into_iter().map(|(_, decl)| decl).collect();

    let mut entrypoints = Vec::new();
    let pages = pages
        .into_iter()
        .map(|mut page| {
            functions.extend(page.island.take());
            page.declare(&mut entrypoints)
        })
        .collect();

    let tests = IrTests {
        tests,
        assertions: compiler.assertions,
    };
    let program = flat_transform::eliminate_unused_types(FlatProgram {
        types: lower_type_declarations(registry),
        functions,
        lambdas: compiler.lambdas,
        entrypoints,
        value_ids,
        function_ids,
    });
    if let Err(error) = flat_typecheck::typecheck(&program) {
        panic!("typed_to_flat produced an ill-typed program: {error:?}");
    }
    (program, pages, tests)
}

/// A function compiled for one list of attributes supplied to its rest.
#[derive(Clone)]
struct Specialization {
    module: DocumentId,
    owner: Option<TypeHead>,
    name: FunctionName,
    type_args: Vec<(TypeName, DataType)>,
    /// The attributes supplied to the rest, with their types, in the order
    /// they render: those written at the call, then those the call forwards
    /// from the rest of the calling function.
    shape: Vec<(AttributeName, Type)>,
    id: FunctionId,
}

/// A page whose head and body are compiled but not yet declared as
/// functions: the parameters and the body of each.
struct CompiledPage {
    name: TypeName,
    head: Option<(IrModifier, Vec<IrParameter<FlatDataType>>, FlatBlock)>,
    body: (IrModifier, Vec<IrParameter<FlatDataType>>, FlatBlock),
    island: Option<FlatFunction>,
}

impl CompiledPage {
    /// Declare the head and the body as entrypoints and point the page at them.
    fn declare(self, entrypoints: &mut Vec<FlatEntrypoint>) -> IrPage {
        let mut declare = |name: &str, (modifier, parameters, body)| {
            let id = EntrypointId::new(entrypoints.len());
            entrypoints.push(FlatEntrypoint {
                name: FunctionName::new(CheapString::new(name.to_string()))
                    .expect("a page member name is valid"),
                modifier,
                parameters,
                body,
            });
            id
        };
        let head = self.head.map(|head| declare("head", head));
        let body = declare("body", self.body);
        IrPage {
            name: self.name,
            head,
            body,
        }
    }
}

struct Compiler<'a> {
    value_id_counter: &'a mut ValueIdCounter,
    function_id_counter: &'a mut FunctionIdCounter,
    registry: &'a TypeRegistry,
    /// The specializations calls have requested so far, in request order.
    specializations: Vec<Specialization>,
    /// The name each variable in scope stands for.
    scopes: Vec<Vec<(VarName, ValueId)>>,
    /// The parameters of the function being compiled, those it declares and
    /// those its rest adds from a function it is spread into. A forwarded
    /// parameter reads these, so a binding in the body that reuses the name
    /// does not capture it.
    params: HashMap<VarName, ValueId>,
    /// The attributes the specialization being compiled receives through its
    /// rest, each with the parameter that holds it, in the order they
    /// render. The spread reads these. They are not in scope by name.
    rest: Vec<(AttributeName, Type, ValueId)>,
    type_args: HashMap<TypeName, DataType>,
    /// The bindings of the block being compiled, in evaluation order.
    bindings: Vec<FlatBinding>,
    context: IrModifier,
    lambda_id_counter: LambdaIdCounter,
    lambdas: Vec<FlatLambda>,
    types: HashMap<ValueId, FlatType>,
    /// The assertions compiled so far, by the id of each.
    assertions: Vec<IrAssertion>,
    asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
}

impl<'a> Compiler<'a> {
    fn new(
        value_id_counter: &'a mut ValueIdCounter,
        function_id_counter: &'a mut FunctionIdCounter,
        registry: &'a TypeRegistry,
        asset_path_rewriter: Option<Arc<dyn AssetPathRewriter>>,
    ) -> Self {
        Compiler {
            value_id_counter,
            function_id_counter,
            registry,
            specializations: Vec::new(),
            scopes: vec![Vec::new()],
            params: HashMap::new(),
            rest: Vec::new(),
            type_args: HashMap::new(),
            bindings: Vec::new(),
            context: IrModifier::Pure,
            lambda_id_counter: LambdaIdCounter::new(),
            lambdas: Vec::new(),
            types: HashMap::new(),
            assertions: Vec::new(),
            asset_path_rewriter,
        }
    }

    fn compile_function_decl(
        &mut self,
        decl: &TypedFunctionDeclaration,
        type_args: Vec<(TypeName, DataType)>,
        shape: Vec<(AttributeName, Type)>,
        function: IrFunction,
    ) -> FlatFunction {
        self.push_scope();
        self.type_args = type_args.into_iter().collect();

        let mut parameters = Vec::with_capacity(decl.params.len() + shape.len());
        for param in &decl.params {
            let var = self.bind(&param.var_name);
            self.params.insert(param.var_name.clone(), var);
            let typ = lower_type(self.registry, &self.type_args, &param.var_type);
            self.types.insert(var, typ.clone());
            parameters.push(IrParameter {
                name: param.var_name.clone().into(),
                binder: IrBinder { var, typ },
            });
        }
        // Each attribute the specialization receives through its rest is a
        // parameter of its own, after the declared ones and in the order of
        // the shape, as a call passes them.
        for (name, typ) in shape {
            let var = self.value_id_counter.next();
            let binder = IrBinder {
                var,
                typ: lower_type(self.registry, &self.type_args, &typ),
            };
            self.types.insert(var, binder.typ.clone());
            self.rest.push((name.clone(), typ, var));
            parameters.push(IrParameter { name, binder });
        }

        let modifier = IrModifier::from_typed(decl.modifier);
        let outer = std::mem::replace(&mut self.context, modifier);
        let body = match &decl.return_type {
            Type::Html(_) => self.compile_html_block(&decl.body),
            Type::Data(_) => self.compile_value_block(&decl.body),
        };
        self.context = outer;
        let return_type = lower_type(self.registry, &self.type_args, &decl.return_type);
        let declaration = FlatFunction {
            function,
            modifier,
            parameters,
            return_type,
            body,
        };
        self.pop_scope();
        self.params.clear();
        self.rest.clear();
        self.type_args.clear();
        declaration
    }

    fn compile_page_decl(&mut self, page: TypedPageDeclaration) -> CompiledPage {
        let head = page
            .head
            .as_ref()
            .map(|head| self.compile_page_member(&page.params, head));
        let (modifier, parameters, body) = self.compile_page_member(&page.params, &page.body);
        if modifier != IrModifier::State {
            return CompiledPage {
                name: page.name,
                head,
                body: (modifier, parameters, body),
                island: None,
            };
        }
        let function = IrFunction::new(
            self.function_id_counter.next(),
            FunctionName::new(CheapString::new("body".to_string()))
                .expect("body is a function name"),
        );
        let entry_parameters: Vec<IrParameter<FlatDataType>> = parameters
            .iter()
            .map(|parameter| IrParameter {
                name: parameter.name.clone(),
                binder: IrBinder {
                    var: self.value_id_counter.next(),
                    typ: parameter.binder.typ.clone(),
                },
            })
            .collect();
        let island = self.value_id_counter.next();
        let entry = FlatBlock {
            bindings: vec![IrBinding {
                binder: IrBinder {
                    var: island,
                    typ: FlatType::HTML,
                },
                op: FlatOp::Island(
                    function.id,
                    entry_parameters
                        .iter()
                        .map(|parameter| parameter.binder.var)
                        .collect(),
                ),
            }],
            result: island,
        };
        CompiledPage {
            name: page.name,
            head,
            body: (IrModifier::Pure, entry_parameters, entry),
            island: Some(FlatFunction {
                function,
                modifier: IrModifier::State,
                parameters: parameters
                    .into_iter()
                    .map(|parameter| IrParameter {
                        name: parameter.name,
                        binder: IrBinder {
                            var: parameter.binder.var,
                            typ: FlatType::Data(parameter.binder.typ),
                        },
                    })
                    .collect(),
                return_type: FlatType::HTML,
                body,
            }),
        }
    }

    /// Compile the head or the body of a page as an entrypoint
    /// that declares the page's parameters, each with a name of its own.
    fn compile_page_member(
        &mut self,
        params: &[TypedParameter],
        member: &TypedPageMember,
    ) -> (IrModifier, Vec<IrParameter<FlatDataType>>, FlatBlock) {
        self.push_scope();
        let parameters = params
            .iter()
            .map(|param| {
                let var = self.bind(&param.var_name);
                let typ = match &param.var_type {
                    Type::Data(typ) => lower_data_type(self.registry, &self.type_args, typ),
                    _ => panic!("a page parameter must have a data type"),
                };
                self.types.insert(var, FlatType::Data(typ.clone()));
                IrParameter {
                    name: param.var_name.clone().into(),
                    binder: IrBinder { var, typ },
                }
            })
            .collect();
        let modifier = IrModifier::from_typed(member.modifier);
        let outer = std::mem::replace(&mut self.context, modifier);
        let body = self.compile_html_block(&member.body);
        self.context = outer;
        self.pop_scope();
        (modifier, parameters, body)
    }

    /// Compile `expr`, which computes a value, as a block of its own,
    /// holding the bindings of its parts outside any nested block.
    fn compile_value_block(&mut self, expr: &TypedExpr) -> FlatBlock {
        self.data_block(|cx| cx.compile_expr(expr))
    }

    /// Compile `expr`, which renders Html, as a block of its own, holding
    /// the bindings of its parts outside any nested block.
    fn compile_html_block(&mut self, expr: &TypedExpr) -> FlatBlock {
        self.html_block(|cx| cx.compile_expr(expr))
    }

    /// The block of the bindings `f` pushes, whose result is the value `f`
    /// returns.
    fn data_block(&mut self, f: impl FnOnce(&mut Self) -> ValueId) -> FlatBlock {
        let holds_state = self.context == IrModifier::State;
        let outer = std::mem::take(&mut self.bindings);
        let result = f(self);
        let bindings = std::mem::replace(&mut self.bindings, outer)
            .into_iter()
            .inspect(|binding| {
                let stateful = matches!(binding.op, FlatOp::State(_) | FlatOp::Interval(..));
                assert!(
                    holds_state || !stateful,
                    "a block that computes a value outside a state fn binds no state or interval"
                );
            })
            .collect();
        IrBlock { bindings, result }
    }

    /// The block of the bindings `f` pushes, whose result is the Html `f`
    /// returns.
    fn html_block(&mut self, f: impl FnOnce(&mut Self) -> ValueId) -> FlatBlock {
        let outer = std::mem::take(&mut self.bindings);
        let result = f(self);
        IrBlock {
            bindings: std::mem::replace(&mut self.bindings, outer),
            result,
        }
    }

    /// Bind `op` to a fresh name of type `typ`, which is a value, in the
    /// block being compiled, and return the name.
    fn push(&mut self, typ: Type, op: FlatOp) -> ValueId {
        let typ = lower_type(self.registry, &self.type_args, &typ);
        assert!(
            matches!(typ, FlatType::Data(_)),
            "an op of a value produces a value"
        );
        let name = self.value_id_counter.next();
        self.types.insert(name, typ.clone());
        self.bindings.push(IrBinding {
            binder: IrBinder { var: name, typ },
            op,
        });
        name
    }

    /// Bind `op` to a fresh name of type Html in the block being compiled,
    /// and return the name.
    fn push_html(&mut self, op: FlatOp) -> ValueId {
        self.bind_html(FlatType::HTML, op)
    }

    /// Bind `op` to a fresh name of type `typ` in the block being compiled,
    /// and return the name.
    fn bind_html(&mut self, typ: FlatType, op: FlatOp) -> ValueId {
        let name = self.value_id_counter.next();
        self.types.insert(name, typ.clone());
        self.bindings.push(IrBinding {
            binder: IrBinder { var: name, typ },
            op,
        });
        name
    }

    /// Compile the arms of a match, each body as a block of `compile_block`
    /// with the names its pattern binds in scope.
    fn compile_arms(
        &mut self,
        arms: &[(TypedPattern, TypedExpr)],
        compile_block: impl Fn(&mut Self, &TypedExpr) -> FlatBlock,
    ) -> Vec<FlatMatchArm> {
        arms.iter()
            .map(|(pattern, body)| {
                self.push_scope();
                let pattern = self.compile_pattern(pattern);
                let body = compile_block(self, body);
                self.pop_scope();
                FlatMatchArm { pattern, body }
            })
            .collect()
    }

    fn close_lambda(
        &mut self,
        modifier: IrModifier,
        parameters: Vec<IrBinder<FlatType>>,
        return_type: FlatType,
        body: FlatBlock,
    ) -> FlatOp {
        let id = self.lambda_id_counter.next();
        let (lambda, captured) =
            FlatLambda::closing(id, modifier, parameters, return_type, body, |name| {
                let var = self.value_id_counter.next();
                let typ = self.types[&name].clone();
                self.types.insert(var, typ.clone());
                IrBinder { var, typ }
            });
        self.lambdas.push(lambda);
        FlatOp::Lambda(id, captured)
    }

    fn push_scope(&mut self) {
        self.scopes.push(Vec::new());
    }

    fn pop_scope(&mut self) {
        self.scopes.pop().expect("scope stack should not be empty");
    }

    fn bind(&mut self, name: &VarName) -> ValueId {
        let id = self.value_id_counter.next();
        self.name(name, id);
        id
    }

    fn name(&mut self, name: &VarName, id: ValueId) {
        self.scopes
            .last_mut()
            .expect("scope stack should not be empty")
            .push((name.clone(), id));
    }

    fn destructure(&mut self, pattern: &TypedPattern, value: ValueId, typ: &DataType) {
        match pattern {
            Pattern::Wildcard => {}
            Pattern::Binding(binder) => self.name(&binder.var, value),
            Pattern::Constructor {
                constructor: Constructor::Tuple,
                args,
                ..
            } => {
                let DataType::Tuple(elements) = typ else {
                    unreachable!("a tuple pattern matches a tuple, not {typ}");
                };
                for (index, (arg, element)) in args.iter().zip(elements).enumerate() {
                    if let Pattern::Wildcard = arg {
                        continue;
                    }
                    let op = FlatOp::Data(IrDataOp::TupleIndex(value, index));
                    let part = self.push(Type::Data(element.clone()), op);
                    self.destructure(arg, part, element);
                }
            }
            Pattern::Constructor {
                constructor: Constructor::Record { .. },
                fields,
                ..
            } => {
                let registry = self.registry;
                let Some(ResolvedType::Record {
                    fields: declared, ..
                }) = registry.resolve(typ)
                else {
                    unreachable!("a record pattern matches a record, not {typ}");
                };
                for field in fields {
                    if let Pattern::Wildcard = field.pattern {
                        continue;
                    }
                    let field_type = &declared[field.index].typ;
                    let op = FlatOp::Data(IrDataOp::FieldAccess(value, field.name.clone()));
                    let part = self.push(Type::Data(field_type.clone()), op);
                    self.destructure(&field.pattern, part, field_type);
                }
            }
            Pattern::Constructor { .. } => unreachable!("a let pattern matches every value"),
        }
    }

    fn resolve(&self, name: &VarName) -> ValueId {
        for scope in self.scopes.iter().rev() {
            if let Some((_, id)) = scope.iter().rev().find(|(n, _)| n == name) {
                return *id;
            }
        }
        panic!("undefined variable: {name}");
    }

    /// Bind the variables of a pattern in the current scope, and return the
    /// pattern with each binding binding the name of its variable.
    fn compile_pattern(&mut self, pattern: &TypedPattern) -> FlatPattern {
        match pattern {
            Pattern::Wildcard => Pattern::Wildcard,
            Pattern::Binding(binder) => {
                let Type::Data(typ) = binder.typ.clone() else {
                    unreachable!("a pattern binds data");
                };
                let var = self.bind(&binder.var);
                let typ = lower_data_type(self.registry, &self.type_args, &typ);
                self.types.insert(var, FlatType::Data(typ.clone()));
                Pattern::Binding(IrBinder { var, typ })
            }
            Pattern::Constructor {
                constructor,
                args,
                fields,
            } => Pattern::Constructor {
                constructor: constructor.clone(),
                args: args.iter().map(|arg| self.compile_pattern(arg)).collect(),
                fields: fields
                    .iter()
                    .map(|field| PatternField {
                        name: field.name.clone(),
                        index: field.index,
                        pattern: self.compile_pattern(&field.pattern),
                    })
                    .collect(),
            },
        }
    }

    /// Push the bindings of `expr` to the block being compiled, and return
    /// the name of its value or its Html.
    fn compile_expr(&mut self, expr: &TypedExpr) -> ValueId {
        let typ = expr.typ();
        let op = match expr {
            TypedExpr::Var { value, .. } => return self.resolve(value),
            TypedExpr::FieldAccess { record, field, .. } => FlatOp::Data(IrDataOp::FieldAccess(
                self.compile_expr(record),
                field.clone(),
            )),
            TypedExpr::BoolNegation { operand, .. } => {
                FlatOp::Data(IrDataOp::BoolNegation(self.compile_expr(operand)))
            }
            TypedExpr::NumericNegation {
                operand,
                operand_type,
            } => FlatOp::Data(IrDataOp::NumericNegation(
                *operand_type,
                self.compile_expr(operand),
            )),
            TypedExpr::Array { elements, .. } => FlatOp::Data(IrDataOp::Array(
                elements.iter().map(|e| self.compile_expr(e)).collect(),
            )),
            TypedExpr::Tuple { elements, .. } => FlatOp::Data(IrDataOp::Tuple(
                elements.iter().map(|e| self.compile_expr(e)).collect(),
            )),
            TypedExpr::Record { fields, .. } => {
                let mut fields: Vec<_> = fields
                    .iter()
                    .map(|(k, v)| (k.clone(), self.compile_expr(v)))
                    .collect();
                let registry = self.registry;
                let Some(ResolvedType::Record {
                    fields: declared, ..
                }) = typ.as_data().and_then(|data| registry.resolve(data))
                else {
                    unreachable!("a record expression is a record, not {typ}");
                };
                fields.sort_by_key(|(name, _)| declared.iter().position(|f| f.name == *name));
                FlatOp::Data(IrDataOp::Record(fields))
            }
            TypedExpr::RecordUpdate { base, fields, .. } => {
                let base = self.compile_expr(base);
                FlatOp::Data(IrDataOp::Record(
                    fields
                        .iter()
                        .map(|(name, field)| {
                            let value = match field {
                                TypedRecordUpdateField::Explicit(value) => self.compile_expr(value),
                                TypedRecordUpdateField::FromBase(field_typ) => self.push(
                                    field_typ.clone(),
                                    FlatOp::Data(IrDataOp::FieldAccess(base, name.clone())),
                                ),
                            };
                            (name.clone(), value)
                        })
                        .collect(),
                ))
            }
            TypedExpr::StringLiteral { value, .. } => {
                FlatOp::Data(IrDataOp::StringLiteral(value.clone()))
            }
            TypedExpr::Asset { path } => {
                let value = match &self.asset_path_rewriter {
                    Some(rewriter) => rewriter.rewrite(path),
                    None => format!("/{}", path.as_str()),
                };
                FlatOp::Data(IrDataOp::StringLiteral(CheapString::new(value)))
            }
            TypedExpr::BoolLiteral { value, .. } => FlatOp::Data(IrDataOp::BoolLiteral(*value)),
            TypedExpr::FloatLiteral { value, .. } => FlatOp::Data(IrDataOp::FloatLiteral(*value)),
            TypedExpr::IntLiteral { value, .. } => FlatOp::Data(IrDataOp::IntLiteral(*value)),
            TypedExpr::StringConcat { parts, .. } => FlatOp::Data(IrDataOp::StringConcat(
                parts.iter().map(|part| self.compile_expr(part)).collect(),
            )),
            TypedExpr::Join { args } => {
                let mut parts = Vec::with_capacity(args.len().saturating_mul(2).saturating_sub(1));
                for (index, arg) in args.iter().enumerate() {
                    if index > 0 {
                        parts.push(self.push(
                            Type::STRING,
                            FlatOp::Data(IrDataOp::StringLiteral(CheapString::new(
                                " ".to_string(),
                            ))),
                        ));
                    }
                    parts.push(self.compile_expr(arg));
                }
                FlatOp::Data(IrDataOp::StringConcat(parts))
            }
            TypedExpr::Format { template, args } => {
                let mut parts = Vec::with_capacity(args.len().saturating_mul(2).saturating_add(1));
                let mut args = args.iter();
                let mut literal = String::new();
                let mut chars = template.as_str().chars().peekable();
                while let Some(ch) = chars.next() {
                    match (ch, chars.peek()) {
                        ('{', Some('}')) => {
                            chars.next();
                            if !literal.is_empty() {
                                parts.push(self.push(
                                    Type::STRING,
                                    FlatOp::Data(IrDataOp::StringLiteral(CheapString::new(
                                        std::mem::take(&mut literal),
                                    ))),
                                ));
                            }
                            let arg = args.next().expect("one argument per placeholder");
                            match arg.typ() {
                                Type::STRING => parts.push(self.compile_expr(arg)),
                                Type::INT => {
                                    let value = self.compile_expr(arg);
                                    parts.push(self.push(
                                        Type::STRING,
                                        FlatOp::Data(IrDataOp::IntToString(value)),
                                    ));
                                }
                                other => {
                                    unreachable!(
                                        "a format! argument is a String or Int, not {other}"
                                    )
                                }
                            }
                        }
                        ('{', Some('{')) | ('}', Some('}')) => {
                            chars.next();
                            literal.push(ch);
                        }
                        ('{' | '}', _) => {
                            unreachable!("the typechecker rejects an unmatched brace")
                        }
                        _ => literal.push(ch),
                    }
                }
                if !literal.is_empty() {
                    parts.push(self.push(
                        Type::STRING,
                        FlatOp::Data(IrDataOp::StringLiteral(CheapString::new(literal))),
                    ));
                }
                FlatOp::Data(IrDataOp::StringConcat(parts))
            }
            TypedExpr::Equals {
                left,
                right,
                operand_type,
            } => FlatOp::Data(IrDataOp::Equals(
                lower_data_type(self.registry, &self.type_args, operand_type),
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            TypedExpr::NotEquals {
                left,
                right,
                operand_type,
            } => {
                // Desugar NotEquals into BoolNegation(Equals(...))
                let equals = FlatOp::Data(IrDataOp::Equals(
                    lower_data_type(self.registry, &self.type_args, operand_type),
                    self.compile_expr(left),
                    self.compile_expr(right),
                ));
                FlatOp::Data(IrDataOp::BoolNegation(self.push(Type::BOOL, equals)))
            }
            TypedExpr::LessThan {
                left,
                right,
                operand_type,
            } => FlatOp::Data(IrDataOp::LessThan(
                *operand_type,
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            // Convert a > b to b < a
            TypedExpr::GreaterThan {
                left,
                right,
                operand_type,
            } => {
                let left = self.compile_expr(left);
                let right = self.compile_expr(right);
                FlatOp::Data(IrDataOp::LessThan(*operand_type, right, left))
            }
            TypedExpr::LessThanOrEqual {
                left,
                right,
                operand_type,
            } => FlatOp::Data(IrDataOp::LessThanOrEqual(
                *operand_type,
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            // Convert a >= b to b <= a
            TypedExpr::GreaterThanOrEqual {
                left,
                right,
                operand_type,
            } => {
                let left = self.compile_expr(left);
                let right = self.compile_expr(right);
                FlatOp::Data(IrDataOp::LessThanOrEqual(*operand_type, right, left))
            }
            // The right operand runs only when the left one is true, so it
            // becomes the true arm. The false arm is false.
            TypedExpr::BoolLogicalAnd { left, right, .. } => FlatOp::Match(FlatMatch {
                subject: self.compile_expr(left),
                arms: vec![
                    FlatMatchArm {
                        pattern: Pattern::Constructor {
                            constructor: Constructor::BoolTrue,
                            args: Vec::new(),
                            fields: Vec::new(),
                        },
                        body: self.compile_value_block(right),
                    },
                    FlatMatchArm {
                        pattern: Pattern::Constructor {
                            constructor: Constructor::BoolFalse,
                            args: Vec::new(),
                            fields: Vec::new(),
                        },
                        body: self.data_block(|cx| {
                            cx.push(Type::BOOL, FlatOp::Data(IrDataOp::BoolLiteral(false)))
                        }),
                    },
                ],
            }),
            // The right operand runs only when the left one is false, so it
            // becomes the false arm. The true arm is true.
            TypedExpr::BoolLogicalOr { left, right, .. } => FlatOp::Match(FlatMatch {
                subject: self.compile_expr(left),
                arms: vec![
                    FlatMatchArm {
                        pattern: Pattern::Constructor {
                            constructor: Constructor::BoolTrue,
                            args: Vec::new(),
                            fields: Vec::new(),
                        },
                        body: self.data_block(|cx| {
                            cx.push(Type::BOOL, FlatOp::Data(IrDataOp::BoolLiteral(true)))
                        }),
                    },
                    FlatMatchArm {
                        pattern: Pattern::Constructor {
                            constructor: Constructor::BoolFalse,
                            args: Vec::new(),
                            fields: Vec::new(),
                        },
                        body: self.compile_value_block(right),
                    },
                ],
            }),
            TypedExpr::NumericAdd {
                left,
                right,
                operand_types,
            } => FlatOp::Data(IrDataOp::NumericAdd(
                *operand_types,
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            TypedExpr::NumericSubtract {
                left,
                right,
                operand_types,
            } => FlatOp::Data(IrDataOp::NumericSubtract(
                *operand_types,
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            TypedExpr::NumericMultiply {
                left,
                right,
                operand_types,
            } => FlatOp::Data(IrDataOp::NumericMultiply(
                *operand_types,
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            TypedExpr::NumericDivide {
                left,
                right,
                operand_types,
            } => FlatOp::Data(IrDataOp::NumericDivide(
                *operand_types,
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            TypedExpr::IntRemainder { left, right } => FlatOp::Data(IrDataOp::IntRemainder(
                self.compile_expr(left),
                self.compile_expr(right),
            )),
            TypedExpr::Enum {
                variant_name,
                fields,
                ..
            } => {
                let mut fields: Vec<_> = fields
                    .iter()
                    .map(|(field_name, field_expr)| {
                        (field_name.clone(), self.compile_expr(field_expr))
                    })
                    .collect();
                let registry = self.registry;
                let Some(ResolvedType::Enum { variants, .. }) =
                    typ.as_data().and_then(|data| registry.resolve(data))
                else {
                    unreachable!("an enum expression is an enum, not {typ}");
                };
                let variant = variants
                    .iter()
                    .find(|variant| variant.name == *variant_name)
                    .unwrap_or_else(|| panic!("{typ} has no variant {variant_name}"));
                fields.sort_by_key(|(name, _)| variant.fields.iter().position(|f| f.name == *name));
                FlatOp::Data(IrDataOp::Enum(variant_name.clone(), fields))
            }
            TypedExpr::Match { subject, arms, .. } => {
                let subject = self.compile_expr(subject);
                if typ == Type::HTML {
                    let arms = self.compile_arms(arms, Self::compile_html_block);
                    return self.push_html(FlatOp::Match(FlatMatch { subject, arms }));
                }
                let arms = self.compile_arms(arms, Self::compile_value_block);
                FlatOp::Match(FlatMatch { subject, arms })
            }
            TypedExpr::Option { value, .. } => FlatOp::Data(match value {
                Some(value) => IrDataOp::OptionSome(self.compile_expr(value)),
                None => IrDataOp::OptionNone,
            }),
            TypedExpr::HtmlConcat { parts } => {
                let mut compiled = Vec::with_capacity(parts.len());
                for part in parts {
                    assert_eq!(
                        part.typ(),
                        Type::HTML,
                        "HtmlConcat must hold Html, but holds {part}"
                    );
                    compiled.push(self.compile_expr(part));
                }
                return self.push_html(FlatOp::HtmlConcat(compiled));
            }
            TypedExpr::HtmlText { value } => {
                return self.push_html(FlatOp::HtmlText(value.clone()));
            }
            TypedExpr::HtmlEscape { expr } => {
                assert_eq!(
                    expr.typ(),
                    Type::STRING,
                    "HtmlEscape must hold a String, but holds {expr}"
                );
                let string = self.compile_expr(expr);
                return self.push_html(FlatOp::HtmlEscape(string));
            }
            TypedExpr::Element {
                element,
                attrs,
                children,
            } => {
                let mut attributes = Vec::with_capacity(attrs.attributes.len() + self.rest.len());
                let mut on_click = None;
                let mut on_input = None;
                let mut on_keydown = None;
                let mut on_focusin = None;
                let mut on_focusout = None;
                let mut shown = None;
                let mut checked = None;
                let mut text = None;
                let title = matches!(element, HtmlElementKind::Title);
                let input = matches!(element, HtmlElementKind::Input);
                let has_value =
                    matches!(element, HtmlElementKind::Input | HtmlElementKind::Textarea);
                for (name, attr) in &attrs.attributes {
                    let attribute = match attr {
                        TypedAttribute::Value(text)
                            if has_value && name.as_str().eq_ignore_ascii_case("value") =>
                        {
                            shown = Some(self.compile_expr(text));
                            continue;
                        }
                        TypedAttribute::Handler(handler) => {
                            let handler = Some(self.compile_expr(handler));
                            match name.as_str().to_ascii_lowercase().as_str() {
                                "on:click" => on_click = handler,
                                "on:input" => on_input = handler,
                                "on:keydown" => on_keydown = handler,
                                "on:focusin" => on_focusin = handler,
                                "on:focusout" => on_focusout = handler,
                                other => unreachable!("{other} is not an event"),
                            }
                            continue;
                        }
                        TypedAttribute::Value(value)
                            if title && name.as_str().eq_ignore_ascii_case("text") =>
                        {
                            text = Some(self.compile_expr(value));
                            continue;
                        }
                        TypedAttribute::Value(value) => {
                            let value = self.compile_expr(value);
                            FlatAttribute::Value(match element.is_url_attribute(name.as_str()) {
                                true => self
                                    .push(Type::STRING, FlatOp::Data(IrDataOp::UrlFilter(value))),
                                false => value,
                            })
                        }
                        TypedAttribute::Presence(present)
                            if input && name.as_str().eq_ignore_ascii_case("checked") =>
                        {
                            checked = Some(self.compile_expr(present));
                            continue;
                        }
                        TypedAttribute::Presence(present) => {
                            FlatAttribute::Presence(self.compile_expr(present))
                        }
                    };
                    attributes.push((name.clone(), attribute));
                }
                // The spread places the attributes the rest receives after
                // those written on the element. A Bool is a boolean
                // attribute, a function the handler of an event, any other
                // type a value. The typechecker rejects a forwarded attribute
                // the element also writes, so every name is new.
                if attrs.spread.is_some() {
                    for (name, typ, value) in self.rest.clone() {
                        let attribute = match typ {
                            Type::Data(DataType::Function(_)) => {
                                let handler = match name.as_str().to_ascii_lowercase().as_str() {
                                    "on:click" => &mut on_click,
                                    "on:input" => &mut on_input,
                                    "on:keydown" => &mut on_keydown,
                                    "on:focusin" => &mut on_focusin,
                                    "on:focusout" => &mut on_focusout,
                                    other => unreachable!("{other} is not an event"),
                                };
                                assert!(handler.is_none(), "a handler is set twice");
                                *handler = Some(value);
                                continue;
                            }
                            Type::BOOL
                                if input && name.as_str().eq_ignore_ascii_case("checked") =>
                            {
                                assert!(checked.is_none(), "a checked is set twice");
                                checked = Some(value);
                                continue;
                            }
                            Type::BOOL => FlatAttribute::Presence(value),
                            _ if has_value && name.as_str().eq_ignore_ascii_case("value") => {
                                assert!(shown.is_none(), "a value is set twice");
                                shown = Some(value);
                                continue;
                            }
                            _ if title && name.as_str().eq_ignore_ascii_case("text") => {
                                assert!(text.is_none(), "a text is set twice");
                                text = Some(value);
                                continue;
                            }
                            _ => FlatAttribute::Value(
                                match element.is_url_attribute(name.as_str()) {
                                    true => self.push(
                                        Type::STRING,
                                        FlatOp::Data(IrDataOp::UrlFilter(value)),
                                    ),
                                    false => value,
                                },
                            ),
                        };
                        assert!(
                            !attributes.iter().any(|(set, _)| *set == name),
                            "an attribute is set twice"
                        );
                        attributes.push((name, attribute));
                    }
                }
                let children = match (element.is_void(), text) {
                    (true, _) => None,
                    (false, Some(text)) => Some(self.push_html(FlatOp::HtmlEscape(text))),
                    (false, None) => Some(match &**children {
                        CallArg::Written(expr) => self.compile_expr(expr),
                        CallArg::Forwarded(name) => self.params[name],
                    }),
                };
                return self.push_html(FlatOp::HtmlElement(FlatHtmlElement {
                    element: element.clone(),
                    attributes,
                    children,
                    value: shown,
                    checked,
                    on_click,
                    on_input,
                    on_keydown,
                    on_focusin,
                    on_focusout,
                }));
            }
            TypedExpr::Call {
                owner,
                function_name,
                module,
                type_args,
                args,
                rest,
                is_island_boundary,
                ..
            } => {
                let type_args: Vec<(TypeName, DataType)> = type_args
                    .iter()
                    .map(|(name, typ)| {
                        let typ = typ
                            .substitute(&self.type_args)
                            .expect("a type parameter in scope has an argument");
                        (name.clone(), typ)
                    })
                    .collect();
                // The typechecker orders the arguments as the callee
                // declares its parameters.
                let mut compiled_args: Vec<ValueId> = args
                    .iter()
                    .map(|(_, value)| match value {
                        CallArg::Written(expr) => self.compile_expr(expr),
                        CallArg::Forwarded(name) => self.params[name],
                    })
                    .collect();
                // The attributes supplied to the callee's rest select the
                // specialization, and are passed to the parameters it has
                // for them, in the order of its shape: those written at the
                // call first, then those the spread forwards from the rest
                // of the calling function.
                let mut shape = Vec::new();
                if let Some((_, attrs)) = rest {
                    for (name, attr) in &attrs.attributes {
                        let (typ, value) = match attr {
                            TypedAttribute::Value(value) => {
                                (Type::STRING, self.compile_expr(value))
                            }
                            TypedAttribute::Presence(present) => {
                                (Type::BOOL, self.compile_expr(present))
                            }
                            TypedAttribute::Handler(handler) => {
                                (handler.typ(), self.compile_expr(handler))
                            }
                        };
                        compiled_args.push(value);
                        shape.push((name.clone(), typ));
                    }
                    if attrs.spread.is_some() {
                        for (name, typ, var) in self.rest.clone() {
                            compiled_args.push(var);
                            shape.push((name, typ));
                        }
                    }
                }
                // An attribute renders as the caller spelled it, so shapes
                // compare by spelling, not as attribute names compare.
                let existing = self.specializations.iter().find(|s| {
                    s.module == *module
                        && s.owner == *owner
                        && s.name == *function_name
                        && s.type_args == type_args
                        && s.shape.len() == shape.len()
                        && s.shape.iter().zip(&shape).all(|((a, a_typ), (b, b_typ))| {
                            a.as_str() == b.as_str() && a_typ == b_typ
                        })
                });
                let id = match existing {
                    Some(existing) => existing.id,
                    None => {
                        let id = self.function_id_counter.next();
                        self.specializations.push(Specialization {
                            module: module.clone(),
                            owner: owner.clone(),
                            name: function_name.clone(),
                            type_args,
                            shape,
                            id,
                        });
                        id
                    }
                };
                if *is_island_boundary {
                    return self.push_html(FlatOp::Island(id, compiled_args));
                }
                if typ == Type::HTML {
                    return self.push_html(FlatOp::Call(id, compiled_args));
                }
                FlatOp::Call(id, compiled_args)
            }
            // A let binds nothing. Its variable is the name of its value, in
            // a scope that the block's lets share and that holds the tail,
            // and the variables of a pattern are names of the elements and
            // fields it reads out of the value.
            TypedExpr::Block { statements, tail } => {
                self.push_scope();
                for statement in statements {
                    let binding = match statement {
                        TypedStatement::Let(binding) => binding,
                        TypedStatement::Expr(expr) => {
                            self.compile_expr(expr);
                            continue;
                        }
                    };
                    let value = self.compile_expr(&binding.value);
                    match &binding.pattern {
                        Pattern::Binding(binder) => self.name(&binder.var, value),
                        pattern => {
                            let Type::Data(data) = binding.value.typ() else {
                                unreachable!("a let pattern other than a name takes data apart");
                            };
                            self.destructure(pattern, value, &data);
                        }
                    }
                }
                let tail = self.compile_expr(tail);
                self.pop_scope();
                return tail;
            }
            TypedExpr::For {
                pattern,
                array,
                key,
                body,
                ..
            } => {
                assert_eq!(
                    typ,
                    Type::HTML,
                    "For must fold into Html, but folds into {typ}"
                );
                let Type::Data(DataType::Array(element)) = array.typ() else {
                    unreachable!("a for loop iterates an Array");
                };
                let element_type = lower_data_type(self.registry, &self.type_args, &element);
                let array = self.compile_expr(array);
                let key = key.as_ref().map(|key| {
                    let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                    self.push_scope();
                    let parameter = IrBinder {
                        var: self.value_id_counter.next(),
                        typ: FlatType::Data(element_type.clone()),
                    };
                    self.types.insert(parameter.var, parameter.typ.clone());
                    let body = self.data_block(|cx| {
                        cx.destructure(pattern, parameter.var, &element);
                        cx.compile_expr(key)
                    });
                    self.pop_scope();
                    self.context = outer;
                    let result = lower_type(self.registry, &self.type_args, &key.typ());
                    let typ = FlatType::Data(FlatDataType::Function(FlatSignature {
                        modifier: IrModifier::Pure,
                        parameters: vec![parameter.typ.clone()],
                        result: Box::new(result.clone()),
                    }));
                    let op = self.close_lambda(IrModifier::Pure, vec![parameter], result, body);
                    self.bind_html(typ, op)
                });
                self.push_scope();
                let var = match pattern {
                    Pattern::Wildcard => None,
                    _ => Some(IrBinder {
                        var: self.value_id_counter.next(),
                        typ: element_type,
                    }),
                };
                if let Some(binder) = &var {
                    self.types
                        .insert(binder.var, FlatType::Data(binder.typ.clone()));
                }
                let body = self.html_block(|cx| {
                    if let Some(binder) = &var {
                        cx.destructure(pattern, binder.var, &element);
                    }
                    cx.compile_expr(body)
                });
                self.pop_scope();
                return self.push_html(FlatOp::HtmlFor(FlatFor {
                    var,
                    array,
                    key,
                    body,
                }));
            }
            TypedExpr::Assert { condition, range } => {
                let condition = self.compile_expr(condition);
                let expected = self.push(Type::BOOL, FlatOp::Data(IrDataOp::BoolLiteral(true)));
                let assertion = AssertionId::new(self.assertions.len());
                self.assertions.push(IrAssertion {
                    range: range.clone(),
                    reports_operands: false,
                });
                FlatOp::AssertEq(assertion, condition, expected)
            }
            TypedExpr::AssertEq { left, right, range } => {
                let left = self.compile_expr(left);
                let right = self.compile_expr(right);
                let assertion = AssertionId::new(self.assertions.len());
                self.assertions.push(IrAssertion {
                    range: range.clone(),
                    reports_operands: true,
                });
                FlatOp::AssertEq(assertion, left, right)
            }
            TypedExpr::State { initial, .. } => FlatOp::State(self.compile_expr(initial)),
            TypedExpr::Interval { period, handler } => {
                let period = self.compile_expr(period);
                let handler = self.compile_expr(handler);
                FlatOp::Interval(period, handler)
            }
            TypedExpr::KeydownListener { handler } => {
                FlatOp::KeydownListener(self.compile_expr(handler))
            }
            TypedExpr::Lambda { params, body, .. } => {
                let Type::Data(DataType::Function(function)) = &typ else {
                    unreachable!("a lambda has a function type");
                };
                let outer =
                    std::mem::replace(&mut self.context, IrModifier::from_typed(function.modifier));
                self.push_scope();
                let parameters: Vec<IrBinder<FlatType>> = params
                    .iter()
                    .map(|(_, typ)| IrBinder {
                        var: self.value_id_counter.next(),
                        typ: lower_type(self.registry, &self.type_args, typ),
                    })
                    .collect();
                for parameter in &parameters {
                    self.types.insert(parameter.var, parameter.typ.clone());
                }
                let compile_body = |cx: &mut Self| {
                    for ((pattern, typ), parameter) in params.iter().zip(&parameters) {
                        match (pattern, typ) {
                            (Pattern::Binding(binder), _) => cx.name(&binder.var, parameter.var),
                            (Pattern::Wildcard, _) => {}
                            (pattern, Type::Data(data)) => {
                                cx.destructure(pattern, parameter.var, data);
                            }
                            (_, typ) => {
                                unreachable!("a parameter of type {typ} is not taken apart")
                            }
                        }
                    }
                    cx.compile_expr(body)
                };
                let body = if typ.renders_html() {
                    self.html_block(compile_body)
                } else {
                    self.data_block(compile_body)
                };
                self.pop_scope();
                self.context = outer;
                self.close_lambda(
                    IrModifier::from_typed(function.modifier),
                    parameters,
                    lower_type(self.registry, &self.type_args, &function.result),
                    body,
                )
            }
            TypedExpr::Apply { callee, args, .. } => {
                let closure = self.resolve(callee);
                let args = args.iter().map(|arg| self.compile_expr(arg)).collect();
                if typ == Type::HTML {
                    return self.push_html(FlatOp::Apply(closure, args));
                }
                FlatOp::Apply(closure, args)
            }
            TypedExpr::ArrayLength { array } => {
                FlatOp::Data(IrDataOp::ArrayLength(self.compile_expr(array)))
            }
            TypedExpr::StringContains { string, other } => {
                let string = self.compile_expr(string);
                FlatOp::Data(IrDataOp::StringContains(string, self.compile_expr(other)))
            }
            TypedExpr::StringStartsWith { string, other } => {
                let string = self.compile_expr(string);
                FlatOp::Data(IrDataOp::StringStartsWith(string, self.compile_expr(other)))
            }
            TypedExpr::StringEndsWith { string, other } => {
                let string = self.compile_expr(string);
                FlatOp::Data(IrDataOp::StringEndsWith(string, self.compile_expr(other)))
            }
            TypedExpr::StringEncodeUriComponent { string } => FlatOp::Data(
                IrDataOp::StringEncodeUriComponent(self.compile_expr(string)),
            ),
            TypedExpr::StringLength { string } => {
                FlatOp::Data(IrDataOp::StringLength(self.compile_expr(string)))
            }
            TypedExpr::StringSlice { string, start, end } => {
                let string = self.compile_expr(string);
                let start = self.compile_expr(start);
                FlatOp::Data(IrDataOp::StringSlice(string, start, self.compile_expr(end)))
            }
            TypedExpr::ArrayIsEmpty { array } => {
                FlatOp::Data(IrDataOp::ArrayIsEmpty(self.compile_expr(array)))
            }
            TypedExpr::ArrayGet { array, index, .. } => {
                let array = self.compile_expr(array);
                FlatOp::Data(IrDataOp::ArrayGet(array, self.compile_expr(index)))
            }
            TypedExpr::Range { start, end } => {
                let start = self.compile_expr(start);
                FlatOp::Data(IrDataOp::ArrayFromRange(start, self.compile_expr(end)))
            }
            TypedExpr::RangeInclusive { start, end } => {
                let start = self.compile_expr(start);
                FlatOp::Data(IrDataOp::ArrayFromRangeInclusive(
                    start,
                    self.compile_expr(end),
                ))
            }
            TypedExpr::ArrayFilter { array, f }
            | TypedExpr::ArrayMap { array, f, .. }
            | TypedExpr::ArrayAll { array, f }
            | TypedExpr::ArrayAny { array, f }
            | TypedExpr::ArrayFind { array, f, .. } => {
                let Type::Data(DataType::Array(element)) = array.typ() else {
                    unreachable!("filter, map, all, any and find loop over an Array");
                };
                let (kind, result) = match (expr, &typ) {
                    (TypedExpr::ArrayFilter { .. }, _) => (ArrayLoopKind::Filter, Type::BOOL),
                    (TypedExpr::ArrayAll { .. }, _) => (ArrayLoopKind::All, Type::BOOL),
                    (TypedExpr::ArrayAny { .. }, _) => (ArrayLoopKind::Any, Type::BOOL),
                    (TypedExpr::ArrayFind { .. }, _) => (ArrayLoopKind::Find, Type::BOOL),
                    (_, Type::Data(DataType::Array(result))) => {
                        (ArrayLoopKind::Map, Type::Data((**result).clone()))
                    }
                    _ => unreachable!("a map gives an Array"),
                };
                let element_type =
                    FlatType::Data(lower_data_type(self.registry, &self.type_args, &element));
                let array = self.compile_expr(array);
                let (var, body) = match f.as_ref() {
                    TypedExpr::Lambda { params, body, .. } => {
                        let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                        self.push_scope();
                        let var = self.value_id_counter.next();
                        self.types.insert(var, element_type.clone());
                        let body = self.data_block(|cx| {
                            cx.destructure(&params[0].0, var, &element);
                            cx.compile_expr(body)
                        });
                        self.pop_scope();
                        self.context = outer;
                        (var, body)
                    }
                    f => {
                        let f = self.compile_expr(f);
                        let var = self.value_id_counter.next();
                        self.types.insert(var, element_type.clone());
                        let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                        let body =
                            self.data_block(|cx| cx.push(result, FlatOp::Apply(f, vec![var])));
                        self.context = outer;
                        (var, body)
                    }
                };
                let FlatType::Data(element_type) = element_type else {
                    unreachable!("an element is data");
                };
                FlatOp::ArrayLoop(FlatArrayLoop {
                    kind,
                    var: IrBinder {
                        var,
                        typ: element_type,
                    },
                    array,
                    body,
                })
            }
            TypedExpr::ArrayFold { array, init, f, .. } => {
                let Type::Data(DataType::Array(element)) = array.typ() else {
                    unreachable!("a fold loops over an Array");
                };
                let Type::Data(result) = &typ else {
                    unreachable!("a fold gives data");
                };
                let element_type = lower_data_type(self.registry, &self.type_args, &element);
                let result_type = lower_data_type(self.registry, &self.type_args, result);
                let array = self.compile_expr(array);
                let init = self.compile_expr(init);
                let acc = self.value_id_counter.next();
                self.types.insert(acc, FlatType::Data(result_type.clone()));
                let var = self.value_id_counter.next();
                self.types.insert(var, FlatType::Data(element_type.clone()));
                let body = match f.as_ref() {
                    TypedExpr::Lambda { params, body, .. } => {
                        let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                        self.push_scope();
                        let body = self.data_block(|cx| {
                            cx.destructure(&params[0].0, acc, result);
                            cx.destructure(&params[1].0, var, &element);
                            cx.compile_expr(body)
                        });
                        self.pop_scope();
                        self.context = outer;
                        body
                    }
                    f => {
                        let f = self.compile_expr(f);
                        let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                        let body = self.data_block(|cx| {
                            cx.push(typ.clone(), FlatOp::Apply(f, vec![acc, var]))
                        });
                        self.context = outer;
                        body
                    }
                };
                FlatOp::ArrayFold(FlatArrayFold {
                    acc: IrBinder {
                        var: acc,
                        typ: result_type,
                    },
                    var: IrBinder {
                        var,
                        typ: element_type,
                    },
                    array,
                    init,
                    body,
                })
            }
            TypedExpr::OptionMap { option, f, .. } | TypedExpr::OptionAndThen { option, f, .. } => {
                let (Type::Data(DataType::Option(value)), Type::Data(DataType::Option(result))) =
                    (option.typ(), &typ)
                else {
                    unreachable!("a map of an Option gives an Option");
                };
                let inner = FlatType::Data(lower_data_type(self.registry, &self.type_args, &value));
                let (kind, result) = match expr {
                    TypedExpr::OptionMap { .. } => {
                        (OptionMapKind::Map, Type::Data((**result).clone()))
                    }
                    _ => (OptionMapKind::AndThen, typ.clone()),
                };
                let option = self.compile_expr(option);
                let (var, body) = match f.as_ref() {
                    TypedExpr::Lambda { params, body, .. } => {
                        let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                        self.push_scope();
                        let var = self.value_id_counter.next();
                        self.types.insert(var, inner.clone());
                        let body = self.data_block(|cx| {
                            cx.destructure(&params[0].0, var, &value);
                            cx.compile_expr(body)
                        });
                        self.pop_scope();
                        self.context = outer;
                        (var, body)
                    }
                    f => {
                        let f = self.compile_expr(f);
                        let var = self.value_id_counter.next();
                        self.types.insert(var, inner.clone());
                        let outer = std::mem::replace(&mut self.context, IrModifier::Pure);
                        let body =
                            self.data_block(|cx| cx.push(result, FlatOp::Apply(f, vec![var])));
                        self.context = outer;
                        (var, body)
                    }
                };
                let FlatType::Data(inner) = inner else {
                    unreachable!("the value of an Option is data");
                };
                FlatOp::OptionMap(FlatOptionMap {
                    kind,
                    var: IrBinder { var, typ: inner },
                    option,
                    body,
                })
            }
            TypedExpr::ArrayConcat { left, right } => {
                let left = self.compile_expr(left);
                FlatOp::Data(IrDataOp::ArrayConcat(left, self.compile_expr(right)))
            }
            TypedExpr::ArraySlice { array, start, end } => {
                let array = self.compile_expr(array);
                let start = self.compile_expr(start);
                FlatOp::Data(IrDataOp::ArraySlice(array, start, self.compile_expr(end)))
            }
            TypedExpr::ArrayEnumerate { array, .. } => {
                FlatOp::Data(IrDataOp::ArrayEnumerate(self.compile_expr(array)))
            }
            TypedExpr::IntToString { value } => {
                FlatOp::Data(IrDataOp::IntToString(self.compile_expr(value)))
            }
            TypedExpr::FloatToInt { value } => {
                FlatOp::Data(IrDataOp::FloatToInt(self.compile_expr(value)))
            }
            TypedExpr::IntToFloat { value } => {
                FlatOp::Data(IrDataOp::IntToFloat(self.compile_expr(value)))
            }
        };
        self.push(typ, op)
    }
}

fn lower_type_declarations(registry: &TypeRegistry) -> FlatTypeDeclarations {
    let lower_fields = |fields: &[RecordField]| {
        fields
            .iter()
            .map(|field| FlatField {
                name: field.name.clone(),
                typ: lower_data_type(registry, &HashMap::new(), &field.typ),
            })
            .collect()
    };
    FlatTypeDeclarations {
        records: registry
            .records_sorted_by_name()
            .map(|(name, fields)| FlatRecord {
                name: name.clone(),
                fields: lower_fields(fields),
            })
            .collect(),
        enums: registry
            .enums_sorted_by_name()
            .map(|(name, variants)| FlatEnum {
                name: name.clone(),
                variants: variants
                    .iter()
                    .map(|variant| FlatVariant {
                        name: variant.name.clone(),
                        fields: lower_fields(&variant.fields),
                    })
                    .collect(),
            })
            .collect(),
    }
}

fn lower_type(
    registry: &TypeRegistry,
    type_args: &HashMap<TypeName, DataType>,
    typ: &Type,
) -> FlatType {
    match typ {
        Type::Data(data) => FlatType::Data(lower_data_type(registry, type_args, data)),
        Type::Html(_) => FlatType::Html,
    }
}

fn lower_data_type(
    registry: &TypeRegistry,
    type_args: &HashMap<TypeName, DataType>,
    typ: &DataType,
) -> FlatDataType {
    match typ {
        DataType::String => FlatDataType::String,
        DataType::Bool => FlatDataType::Bool,
        DataType::Int => FlatDataType::Int,
        DataType::Float => FlatDataType::Float,
        DataType::Array(element) => {
            FlatDataType::Array(Box::new(lower_data_type(registry, type_args, element)))
        }
        DataType::Option(element) => {
            FlatDataType::Option(Box::new(lower_data_type(registry, type_args, element)))
        }
        DataType::Tuple(elements) => FlatDataType::Tuple(
            elements
                .iter()
                .map(|element| lower_data_type(registry, type_args, element))
                .collect(),
        ),
        DataType::Named { name, .. } => match registry.resolve(typ) {
            Some(ResolvedType::Record { .. }) => FlatDataType::Record(name.clone()),
            Some(ResolvedType::Enum { .. }) => FlatDataType::Enum(name.clone()),
            _ => panic!("type `{name}` must be declared"),
        },
        DataType::Param(name, _) => match type_args.get(name) {
            Some(argument) => lower_data_type(registry, &HashMap::new(), argument),
            None => panic!("type parameter `{name}` must have an argument"),
        },
        DataType::Function(function) => FlatDataType::Function(FlatSignature {
            modifier: IrModifier::from_typed(function.modifier),
            parameters: function
                .parameters
                .iter()
                .map(|parameter| lower_type(registry, type_args, parameter))
                .collect(),
            result: Box::new(lower_type(registry, type_args, &function.result)),
        }),
    }
}

#[cfg(test)]
mod tests {

    use std::fmt::Write as _;

    use crate::session::Session;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;

    /// Compile a program written in source, without optimization.
    fn check(source: &str, expected: Expect) {
        let path = RootContainedFilePath::new("main.hop").unwrap();
        let mut session = Session::new();
        session.update_hop_document(&path, source.to_string());
        let diagnostics = session.diagnostics();
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        let (flat, pages) = session.compile_flat(None, None);
        let mut pages_text = String::new();
        for page in &pages {
            writeln!(pages_text, "{page}").unwrap();
        }
        expected.assert_eq(&format!("{flat}{pages_text}"));
    }

    #[test]
    fn should_compile_the_head_and_the_body() {
        check(
            indoc! {r#"
                page Test() {
                  fn head() -> Html {
                    <title text="Hi"/>
                  }
                  fn body() -> Html {
                    <>Hello World</>
                  }
                }
            "#},
            expect![[r#"
                entrypoint head@e0() -> Html {
                  let v0: String = "Hi"
                  let v1: Html = escape(v0)
                  let v2: Html = element("title", {}, v1)
                  v2
                }
                entrypoint body@e1() -> Html {
                  let v3: Html = text("Hello World")
                  let v4: Html = concat(v3)
                  v4
                }
                page Test: e0, e1
            "#]],
        );
    }

    #[test]
    fn should_compile_text_expression() {
        check(
            indoc! {r#"
                page Test(name: String) {
                  fn body() -> Html {
                    <>Hello {name}</>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  name@v0: String,
                ) -> Html {
                  let v1: Html = text("Hello ")
                  let v2: Html = escape(v0)
                  let v3: Html = concat(v1, v2)
                  v3
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_html_element() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <div>Content</div>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0() -> Html {
                  let v0: Html = text("Content")
                  let v1: Html = concat(v0)
                  let v2: Html = element("div", {}, v1)
                  v2
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_for_html() {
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
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_keep_a_let_in_a_loop_body_or_an_arm_in_that_block() {
        check(
            indoc! {r#"
                page Test(items: Array[String], name: Option[String]) {
                  fn body() -> Html {
                    <ul>
                      {for item in items {
                        let label = item;
                        <li>{label}</li>
                      }}
                      {match name {
                        Some(n) => { let greeting = n; <b>{greeting}</b> },
                        None => <i>anonymous</i>,
                      }}
                    </ul>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  items@v0: Array[String],
                  name@v1: Option[String],
                ) -> Html {
                  let v6: Html = for v2: String in v0 {
                    let v3: Html = escape(v2)
                    let v4: Html = concat(v3)
                    let v5: Html = element("li", {}, v4)
                    v5
                  }
                  let v14: Html = match v1 {
                    Some(v7: String) => {
                      let v8: Html = escape(v7)
                      let v9: Html = concat(v8)
                      let v10: Html = element("b", {}, v9)
                      v10
                    }
                    None => {
                      let v11: Html = text("anonymous")
                      let v12: Html = concat(v11)
                      let v13: Html = element("i", {}, v12)
                      v13
                    }
                  }
                  let v15: Html = concat(v6, v14)
                  let v16: Html = element("ul", {}, v15)
                  v16
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_static_attributes() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <div class="base" id="test">Content</div>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0() -> Html {
                  let v0: String = "base"
                  let v1: String = "test"
                  let v2: Html = text("Content")
                  let v3: Html = concat(v2)
                  let v4: Html = element("div", {class: v0, id: v1}, v3)
                  v4
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_dynamic_attributes() {
        check(
            indoc! {r#"
                page Test(cls: String) {
                  fn body() -> Html {
                    <div class="base" data-value={cls}>Content</div>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  cls@v0: String,
                ) -> Html {
                  let v1: String = "base"
                  let v2: Html = text("Content")
                  let v3: Html = concat(v2)
                  let v4: Html = element("div", {class: v1, data-value: v0}, v3)
                  v4
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_bool_match_html() {
        check(
            indoc! {r#"
                page Test(flag: Bool) {
                  fn body() -> Html {
                    match flag {
                      true => <>yes</>,
                      false => <>no</>,
                    }
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  flag@v0: Bool,
                ) -> Html {
                  let v5: Html = match v0 {
                    true => {
                      let v1: Html = text("yes")
                      let v2: Html = concat(v1)
                      v2
                    }
                    false => {
                      let v3: Html = text("no")
                      let v4: Html = concat(v3)
                      v4
                    }
                  }
                  v5
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_the_short_circuit_operators_to_bool_matches() {
        check(
            indoc! {r#"
                page Test(a: Bool, b: Bool) {
                  fn body() -> Html {
                    <>
                      {match a && !b {
                        true => <>and</>,
                        false => <></>,
                      }}
                      {match a || !b {
                        true => <>or</>,
                        false => <></>,
                      }}
                    </>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  a@v0: Bool,
                  b@v1: Bool,
                ) -> Html {
                  let v4: Bool = match v0 {
                    true => {
                      let v2: Bool = bool_not(v1)
                      v2
                    }
                    false => {
                      let v3: Bool = false
                      v3
                    }
                  }
                  let v8: Html = match v4 {
                    true => {
                      let v5: Html = text("and")
                      let v6: Html = concat(v5)
                      v6
                    }
                    false => {
                      let v7: Html = concat()
                      v7
                    }
                  }
                  let v11: Bool = match v0 {
                    true => {
                      let v9: Bool = true
                      v9
                    }
                    false => {
                      let v10: Bool = bool_not(v1)
                      v10
                    }
                  }
                  let v15: Html = match v11 {
                    true => {
                      let v12: Html = text("or")
                      let v13: Html = concat(v12)
                      v13
                    }
                    false => {
                      let v14: Html = concat()
                      v14
                    }
                  }
                  let v16: Html = concat(v8, v15)
                  v16
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_keep_the_arms_of_a_match_as_written() {
        check(
            indoc! {r#"
                enum Status {
                  Active,
                  Away {since: String},
                }

                page Test(signed_in: Bool, status: Status) {
                  fn body() -> Html {
                    match (signed_in, status) {
                      (true, Status::Away {since}) => <p>{since}</p>,
                      (true, _) => <p>here</p>,
                      (false, _) => <p>guest</p>,
                    }
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  signed_in@v0: Bool,
                  status@v1: Status,
                ) -> Html {
                  let v2: Tuple[Bool, Status] = (v0, v1)
                  let v13: Html = match v2 {
                    (true, Status::Away {since@v3: String}) => {
                      let v4: Html = escape(v3)
                      let v5: Html = concat(v4)
                      let v6: Html = element("p", {}, v5)
                      v6
                    }
                    (true, _) => {
                      let v7: Html = text("here")
                      let v8: Html = concat(v7)
                      let v9: Html = element("p", {}, v8)
                      v9
                    }
                    (false, _) => {
                      let v10: Html = text("guest")
                      let v11: Html = concat(v10)
                      let v12: Html = element("p", {}, v11)
                      v12
                    }
                  }
                  v13
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_void_element() {
        check(
            indoc! {r#"
                page Test() {
                  fn body() -> Html {
                    <br/>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0() -> Html {
                  let v0: Html = element("br", {})
                  v0
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_record_update_of_variable() {
        check(
            indoc! {r#"
                record User {
                  name: String,
                  age: Int,
                }

                page Test(user: User) {
                  fn body() -> Html {
                    <>{(User {...user, name: "Jane"}).name}</>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  user@v0: User,
                ) -> Html {
                  let v1: String = "Jane"
                  let v2: Int = v0.age
                  let v3: User = {name: v1, age: v2}
                  let v4: String = v3.name
                  let v5: Html = escape(v4)
                  let v6: Html = concat(v5)
                  v6
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_record_update_of_expression() {
        check(
            indoc! {r#"
                record State {
                  query: String,
                  num: Int,
                }

                record App {
                  inner: State,
                }

                page Test(app: App) {
                  fn body() -> Html {
                    <>{(State {...app.inner, num: 1}).query}</>
                  }
                }
            "#},
            expect![[r#"
                entrypoint body@e0(
                  app@v0: App,
                ) -> Html {
                  let v1: State = v0.inner
                  let v2: String = v1.query
                  let v3: Int = 1
                  let v4: State = {query: v2, num: v3}
                  let v5: String = v4.query
                  let v6: Html = escape(v5)
                  let v7: Html = concat(v6)
                  v7
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_specialize_a_function_for_each_attribute_list_it_is_called_with() {
        check(
            indoc! {r#"
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest>
                    Go
                  </button>
                }

                page Test() {
                  fn body() -> Html {
                    <>
                      <Button id="a"/>
                      <Button class="b" disabled={true}/>
                      <Button id="c"/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                fn Button@f0(
                  id@v8: String,
                ) -> Html {
                  let v9: Html = text("Go")
                  let v10: Html = concat(v9)
                  let v11: Html = element("button", {id: v8}, v10)
                  v11
                }
                fn Button@f1(
                  class@v12: String,
                  disabled@v13: Bool,
                ) -> Html {
                  let v14: Html = text("Go")
                  let v15: Html = concat(v14)
                  let v16: Html = element("button", {class: v12, disabled: v13}, v15)
                  v16
                }
                entrypoint body@e0() -> Html {
                  let v0: String = "a"
                  let v1: Html = f0(v0)
                  let v2: String = "b"
                  let v3: Bool = true
                  let v4: Html = f1(v2, v3)
                  let v5: String = "c"
                  let v6: Html = f0(v5)
                  let v7: Html = concat(v1, v4, v6)
                  v7
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_specialize_a_function_for_each_list_of_type_arguments_it_is_called_with() {
        check(
            indoc! {r#"
                page Test(a: Option[String], b: Option[Int], c: Option[Int]) {
                  fn body() -> Html {
                    <>
                      <input disabled={a.is_none()}/>
                      <input disabled={b.is_none()}/>
                      <input disabled={c.is_none()}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                fn is_none@f0(
                  self@v10: Option[String],
                ) -> Bool {
                  let v13: Bool = match v10 {
                    Some(_) => {
                      let v11: Bool = false
                      v11
                    }
                    None => {
                      let v12: Bool = true
                      v12
                    }
                  }
                  v13
                }
                fn is_none@f1(
                  self@v14: Option[Int],
                ) -> Bool {
                  let v17: Bool = match v14 {
                    Some(_) => {
                      let v15: Bool = false
                      v15
                    }
                    None => {
                      let v16: Bool = true
                      v16
                    }
                  }
                  v17
                }
                entrypoint body@e0(
                  a@v0: Option[String],
                  b@v1: Option[Int],
                  c@v2: Option[Int],
                ) -> Html {
                  let v3: Bool = f0(v0)
                  let v4: Html = element("input", {disabled: v3})
                  let v5: Bool = f1(v1)
                  let v6: Html = element("input", {disabled: v5})
                  let v7: Bool = f1(v2)
                  let v8: Html = element("input", {disabled: v7})
                  let v9: Html = concat(v4, v6, v8)
                  v9
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_forward_a_rest_through_a_function_into_an_element() {
        check(
            indoc! {r#"
                fn Card(
                  title: String,
                  ...rest: Omit[HtmlDivParams, "children", "title"],
                ) -> Html {
                  <div ...rest>
                    {title}
                  </div>
                }

                fn Panel(...rest: Omit[Params[Card], "id"]) -> Html {
                  <Card id="panel" ...rest/>
                }

                page Test() {
                  fn body() -> Html {
                    <Panel title="Hi" class="wide"/>
                  }
                }
            "#},
            expect![[r#"
                fn Card@f1(
                  title@v7: String,
                  id@v8: String,
                  class@v9: String,
                ) -> Html {
                  let v10: Html = escape(v7)
                  let v11: Html = concat(v10)
                  let v12: Html = element("div", {id: v8, class: v9}, v11)
                  v12
                }
                fn Panel@f0(
                  title@v3: String,
                  class@v4: String,
                ) -> Html {
                  let v5: String = "panel"
                  let v6: Html = f1(v3, v5, v4)
                  v6
                }
                entrypoint body@e0() -> Html {
                  let v0: String = "Hi"
                  let v1: String = "wide"
                  let v2: Html = f0(v0, v1)
                  v2
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_forward_a_click_handler_through_a_rest() {
        check(
            indoc! {r#"
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest></button>
                }

                page Test() {
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
                    <>
                      <Button on:click={mut |_| set_count(|n| n + 1)} class="a"/>
                      <Button class={count.to_string()}/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                fn Button@f0(
                  on:click@v18: MutFn[PointerEvent, Tuple[]],
                  class@v19: String,
                ) -> Html {
                  let v20: Html = concat()
                  let v21: Html = element("button", {class: v19}, v20) on_click v18
                  v21
                }
                fn Button@f1(
                  class@v22: String,
                ) -> Html {
                  let v23: Html = concat()
                  let v24: Html = element("button", {class: v22}, v23)
                  v24
                }
                state fn body@f2() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v1, 1)
                  let v11: MutFn[PointerEvent, Tuple[]] = l1[v3]
                  let v12: String = "a"
                  let v13: Html = f0(v11, v12)
                  let v14: String = int_to_string(v2)
                  let v15: Html = f1(v14)
                  let v16: Html = concat(v13, v15)
                  v16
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
                entrypoint body@e0() -> Html {
                  let v17: Html = island f2()
                  v17
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_specialize_a_recursive_function_with_a_rest() {
        check(
            indoc! {r#"
                fn Nest(
                  depth: Int,
                  ...rest: Omit[HtmlDivParams, "children"],
                ) -> Html {
                  <div ...rest>
                    {match depth > 0 {
                      true => <Nest depth={depth - 1} class="inner"/>,
                      false => <></>,
                    }}
                  </div>
                }

                page Test() {
                  fn body() -> Html {
                    <Nest depth={2} id="outer"/>
                  }
                }
            "#},
            expect![[r#"
                fn Nest@f0(
                  depth@v3: Int,
                  id@v4: String,
                ) -> Html {
                  let v5: Int = 0
                  let v6: Bool = int_lt(v5, v3)
                  let v12: Html = match v6 {
                    true => {
                      let v7: Int = 1
                      let v8: Int = int_sub(v3, v7)
                      let v9: String = "inner"
                      let v10: Html = f1(v8, v9)
                      v10
                    }
                    false => {
                      let v11: Html = concat()
                      v11
                    }
                  }
                  let v13: Html = concat(v12)
                  let v14: Html = element("div", {id: v4}, v13)
                  v14
                }
                fn Nest@f1(
                  depth@v15: Int,
                  class@v16: String,
                ) -> Html {
                  let v17: Int = 0
                  let v18: Bool = int_lt(v17, v15)
                  let v24: Html = match v18 {
                    true => {
                      let v19: Int = 1
                      let v20: Int = int_sub(v15, v19)
                      let v21: String = "inner"
                      let v22: Html = f1(v20, v21)
                      v22
                    }
                    false => {
                      let v23: Html = concat()
                      v23
                    }
                  }
                  let v25: Html = concat(v24)
                  let v26: Html = element("div", {class: v16}, v25)
                  v26
                }
                entrypoint body@e0() -> Html {
                  let v0: Int = 2
                  let v1: String = "outer"
                  let v2: Html = f0(v0, v1)
                  v2
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_name_a_parameter_after_the_attribute_it_receives() {
        check(
            indoc! {r#"
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest>
                    Go
                  </button>
                }

                page Test() {
                  fn body() -> Html {
                    <Button data-x="1" aria-label="go"/>
                  }
                }
            "#},
            expect![[r#"
                fn Button@f0(
                  data-x@v3: String,
                  aria-label@v4: String,
                ) -> Html {
                  let v5: Html = text("Go")
                  let v6: Html = concat(v5)
                  let v7: Html = element("button", {data-x: v3, aria-label: v4}, v6)
                  v7
                }
                entrypoint body@e0() -> Html {
                  let v0: String = "1"
                  let v1: String = "go"
                  let v2: Html = f0(v0, v1)
                  v2
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_only_the_functions_the_pages_reach() {
        check(
            indoc! {r#"
                fn Used() -> Html {
                  <p>used</p>
                }

                fn Unused() -> Html {
                  <p>unused</p>
                }

                fn Uncalled(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                  <div ...rest>
                  </div>
                }

                page Test() {
                  fn body() -> Html {
                    <Used/>
                  }
                }
            "#},
            expect![[r#"
                fn Used@f0() -> Html {
                  let v1: Html = text("used")
                  let v2: Html = concat(v1)
                  let v3: Html = element("p", {}, v2)
                  v3
                }
                entrypoint body@e0() -> Html {
                  let v0: Html = f0()
                  v0
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_lambdas_and_their_applications() {
        check(
            indoc! {r#"
                fn Rows(labels: Array[String], row: Fn[String, Html]) -> Html {
                  <ul>
                    {for label in labels {
                      row(label)
                    }}
                  </ul>
                }

                page Test(labels: Array[String], scale: Int) {
                  fn body() -> Html {
                    let times = |n: Int| n * scale;
                    <Rows labels={labels} row={|label| <li>{label}{times(2).to_string()}</li>}/>
                  }
                }
            "#},
            expect![[r#"
                fn Rows@f0(
                  labels@v17: Array[String],
                  row@v18: Fn[String, Html],
                ) -> Html {
                  let v21: Html = for v19: String in v17 {
                    let v20: Html = v18(v19)
                    v20
                  }
                  let v22: Html = concat(v21)
                  let v23: Html = element("ul", {}, v22)
                  v23
                }
                lambda l0[
                  v4: Int,
                ](
                  v2: Int,
                ) -> Int {
                  let v3: Int = int_mul(v2, v4)
                  v3
                }
                lambda l1[
                  v14: Fn[Int, Int],
                ](
                  v6: String,
                ) -> Html {
                  let v7: Html = escape(v6)
                  let v8: Int = 2
                  let v9: Int = v14(v8)
                  let v10: String = int_to_string(v9)
                  let v11: Html = escape(v10)
                  let v12: Html = concat(v7, v11)
                  let v13: Html = element("li", {}, v12)
                  v13
                }
                entrypoint body@e0(
                  labels@v0: Array[String],
                  scale@v1: Int,
                ) -> Html {
                  let v5: Fn[Int, Int] = l0[v1]
                  let v15: Fn[String, Html] = l1[v5]
                  let v16: Html = f0(v0, v15)
                  v16
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_a_lambda_that_captures_a_parameter_of_the_lambda_around_it() {
        check(
            indoc! {r#"
                page Test {
                  fn body() -> Html {
                    let add = |a: Int| |b: Int| a + b;
                    let add_one = add(1);
                    <div>{add_one(2).to_string()}</div>
                  }
                }
            "#},
            expect![[r#"
                lambda l0[
                  v3: Int,
                ](
                  v1: Int,
                ) -> Int {
                  let v2: Int = int_add(v3, v1)
                  v2
                }
                lambda l1[](
                  v0: Int,
                ) -> Fn[Int, Int] {
                  let v4: Fn[Int, Int] = l0[v0]
                  v4
                }
                entrypoint body@e0() -> Html {
                  let v5: Fn[Int, Fn[Int, Int]] = l1[]
                  let v6: Int = 1
                  let v7: Fn[Int, Int] = v5(v6)
                  let v8: Int = 2
                  let v9: Int = v7(v8)
                  let v10: String = int_to_string(v9)
                  let v11: Html = escape(v10)
                  let v12: Html = concat(v11)
                  let v13: Html = element("div", {}, v12)
                  v13
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_a_function_without_state_modifier_that_returns_the_html_it_takes() {
        check(
            indoc! {r#"
                fn pass(content: Html) -> Html {
                  content
                }

                page Test() {
                  fn body() -> Html {
                    let wrap = |content: Html| pass(content);
                    wrap(<b></b>)
                  }
                }
            "#},
            expect![[r#"
                fn pass@f0(
                  content@v6: Html,
                ) -> Html {
                  v6
                }
                lambda l0[](
                  v0: Html,
                ) -> Html {
                  let v1: Html = f0(v0)
                  v1
                }
                entrypoint body@e0() -> Html {
                  let v2: Fn[Html, Html] = l0[]
                  let v3: Html = concat()
                  let v4: Html = element("b", {}, v3)
                  let v5: Html = v2(v4)
                  v5
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_keep_the_html_lambdas_of_a_function_that_returns_a_value() {
        check(
            indoc! {r#"
                fn width(icon: Fn[Html], scale: Fn[Int, Int], n: Int) -> Int {
                  let wrap = |content: Html| <b>{content}{icon()}</b>;
                  match n <= 0 {
                    true => scale(2),
                    false => width(|| wrap(<i>*</i>), scale, n - 1),
                  }
                }

                page Test(n: Int) {
                  fn body() -> Html {
                    <p>{width(|| <i>*</i>, |m| m + n, 3).to_string()}</p>
                  }
                }
            "#},
            expect![[r#"
                fn width@f0(
                  icon@v15: Fn[Html],
                  scale@v16: Fn[Int, Int],
                  n@v17: Int,
                ) -> Int {
                  let v23: Fn[Html, Html] = l2[v15]
                  let v24: Int = 0
                  let v25: Bool = int_lt_eq(v17, v24)
                  let v37: Int = match v25 {
                    true => {
                      let v26: Int = 2
                      let v27: Int = v16(v26)
                      v27
                    }
                    false => {
                      let v33: Fn[Html] = l3[v23]
                      let v34: Int = 1
                      let v35: Int = int_sub(v17, v34)
                      let v36: Int = f0(v33, v16, v35)
                      v36
                    }
                  }
                  v37
                }
                lambda l0[]() -> Html {
                  let v1: Html = text("*")
                  let v2: Html = concat(v1)
                  let v3: Html = element("i", {}, v2)
                  v3
                }
                lambda l1[
                  v7: Int,
                ](
                  v5: Int,
                ) -> Int {
                  let v6: Int = int_add(v5, v7)
                  v6
                }
                lambda l2[
                  v22: Fn[Html],
                ](
                  v18: Html,
                ) -> Html {
                  let v19: Html = v22()
                  let v20: Html = concat(v18, v19)
                  let v21: Html = element("b", {}, v20)
                  v21
                }
                lambda l3[
                  v32: Fn[Html, Html],
                ]() -> Html {
                  let v28: Html = text("*")
                  let v29: Html = concat(v28)
                  let v30: Html = element("i", {}, v29)
                  let v31: Html = v32(v30)
                  v31
                }
                entrypoint body@e0(
                  n@v0: Int,
                ) -> Html {
                  let v4: Fn[Html] = l0[]
                  let v8: Fn[Int, Int] = l1[v0]
                  let v9: Int = 3
                  let v10: Int = f0(v4, v8, v9)
                  let v11: String = int_to_string(v10)
                  let v12: Html = escape(v11)
                  let v13: Html = concat(v12)
                  let v14: Html = element("p", {}, v13)
                  v14
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_forward_children_through_a_rest_and_read_html_once_in_each_arm() {
        check(
            indoc! {r#"
                fn Callout(open: Bool, children: Html) -> Html {
                  match open {
                    true => <aside>{children}</aside>,
                    false => <details>{children}</details>,
                  }
                }

                fn Tip(...rest: Params[Callout]) -> Html {
                  <Callout ...rest/>
                }

                page Test(open: Bool) {
                  fn body() -> Html {
                    <Tip open={open}>
                      <b>x</b>
                    </Tip>
                  }
                }
            "#},
            expect![[r#"
                fn Callout@f1(
                  open@v9: Bool,
                  children@v10: Html,
                ) -> Html {
                  let v15: Html = match v9 {
                    true => {
                      let v11: Html = concat(v10)
                      let v12: Html = element("aside", {}, v11)
                      v12
                    }
                    false => {
                      let v13: Html = concat(v10)
                      let v14: Html = element("details", {}, v13)
                      v14
                    }
                  }
                  v15
                }
                fn Tip@f0(
                  open@v6: Bool,
                  children@v7: Html,
                ) -> Html {
                  let v8: Html = f1(v6, v7)
                  v8
                }
                entrypoint body@e0(
                  open@v0: Bool,
                ) -> Html {
                  let v1: Html = text("x")
                  let v2: Html = concat(v1)
                  let v3: Html = element("b", {}, v2)
                  let v4: Html = concat(v3)
                  let v5: Html = f0(v0, v4)
                  v5
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_lower_a_state_body_and_a_state_fn_called_outside_state_to_islands() {
        check(
            indoc! {r#"
                state fn Counter(label: String) -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| set_count(|old| old + 1)}>
                    {label} {count.to_string()}
                  </button>
                }
                state fn Panel(label: String) -> Html {
                  <section><Counter label={label}/></section>
                }
                page A(label: String) {
                  state fn body() -> Html {
                    <Counter label={label}/>
                  }
                }
                page B() {
                  fn body() -> Html {
                    <Panel label="B"/>
                  }
                }
            "#},
            expect![[r#"
                state fn Counter@f0(
                  label@v6: String,
                ) -> Html {
                  let v7: Int = 0
                  let v8: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v7)
                  let v9: Int = tuple_index(v8, 0)
                  let v10: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v8, 1)
                  let v18: MutFn[PointerEvent, Tuple[]] = l1[v10]
                  let v19: Html = escape(v6)
                  let v20: Html = text(" ")
                  let v21: String = int_to_string(v9)
                  let v22: Html = escape(v21)
                  let v23: Html = concat(v19, v20, v22)
                  let v24: Html = element("button", {}, v23) on_click v18
                  v24
                }
                state fn Panel@f2(
                  label@v25: String,
                ) -> Html {
                  let v26: Html = f0(v25)
                  let v27: Html = concat(v26)
                  let v28: Html = element("section", {}, v27)
                  v28
                }
                state fn body@f1(
                  label@v0: String,
                ) -> Html {
                  let v1: Html = f0(v0)
                  v1
                }
                lambda l0[](
                  v12: Int,
                ) -> Int {
                  let v13: Int = 1
                  let v14: Int = int_add(v12, v13)
                  v14
                }
                mut lambda l1[
                  v17: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v11: PointerEvent,
                ) -> Tuple[] {
                  let v15: Fn[Int, Int] = l0[]
                  let v16: Tuple[] = v17(v15)
                  v16
                }
                entrypoint body@e0(
                  label@v2: String,
                ) -> Html {
                  let v3: Html = island f1(v2)
                  v3
                }
                entrypoint body@e1() -> Html {
                  let v4: String = "B"
                  let v5: Html = island f2(v4)
                  v5
                }
                page A: e0
                page B: e1
            "#]],
        );
    }

    #[test]
    fn should_compile_states_clicks_and_keys() {
        check(
            indoc! {r#"
                record Item {
                  id: Int,
                  label: String,
                }
                state fn Counter(label: String) -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| set_count(|old| old + 1)}>
                    {label} {count.to_string()}
                  </button>
                }
                page Test() {
                  fn body() -> Html {
                    let items = [Item {id: 1, label: "a"}, Item {id: 2, label: "b"}];
                    <ul>
                      {for item in items key item.id {
                        <li><Counter label={item.label}/></li>
                      }}
                    </ul>
                  }
                }
            "#},
            expect![[r#"
                state fn Counter@f0(
                  label@v18: String,
                ) -> Html {
                  let v19: Int = 0
                  let v20: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v19)
                  let v21: Int = tuple_index(v20, 0)
                  let v22: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v20, 1)
                  let v30: MutFn[PointerEvent, Tuple[]] = l2[v22]
                  let v31: Html = escape(v18)
                  let v32: Html = text(" ")
                  let v33: String = int_to_string(v21)
                  let v34: Html = escape(v33)
                  let v35: Html = concat(v31, v32, v34)
                  let v36: Html = element("button", {}, v35) on_click v30
                  v36
                }
                lambda l0[](
                  v7: Item,
                ) -> Int {
                  let v8: Int = v7.id
                  v8
                }
                lambda l1[](
                  v24: Int,
                ) -> Int {
                  let v25: Int = 1
                  let v26: Int = int_add(v24, v25)
                  v26
                }
                mut lambda l2[
                  v29: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v23: PointerEvent,
                ) -> Tuple[] {
                  let v27: Fn[Int, Int] = l1[]
                  let v28: Tuple[] = v29(v27)
                  v28
                }
                entrypoint body@e0() -> Html {
                  let v0: Int = 1
                  let v1: String = "a"
                  let v2: Item = {id: v0, label: v1}
                  let v3: Int = 2
                  let v4: String = "b"
                  let v5: Item = {id: v3, label: v4}
                  let v6: Array[Item] = [v2, v5]
                  let v9: Fn[Item, Int] = l0[]
                  let v15: Html = for v10: Item in v6 key v9 {
                    let v11: String = v10.label
                    let v12: Html = island f0(v11)
                    let v13: Html = concat(v12)
                    let v14: Html = element("li", {}, v13)
                    v14
                  }
                  let v16: Html = concat(v15)
                  let v17: Html = element("ul", {}, v16)
                  v17
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_pass_a_handler_to_an_element_through_a_parameter() {
        check(
            indoc! {r#"
                fn Button(on_press: MutFn[PointerEvent, Tuple[]], children: Html) -> Html {
                  <button on:click={on_press}>{children}</button>
                }
                page Test() {
                  state fn body() -> Html {
                    let (on, set_on) = create_state(false);
                    <Button on_press={mut |_| set_on(|old| !old)}>
                      {match on {true => "on", false => "off"}}
                    </Button>
                  }
                }
            "#},
            expect![[r#"
                fn Button@f0(
                  on_press@v18: MutFn[PointerEvent, Tuple[]],
                  children@v19: Html,
                ) -> Html {
                  let v20: Html = concat(v19)
                  let v21: Html = element("button", {}, v20) on_click v18
                  v21
                }
                state fn body@f1() -> Html {
                  let v0: Bool = false
                  let v1: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = state(v0)
                  let v2: Bool = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Bool, Bool], Tuple[]] = tuple_index(v1, 1)
                  let v10: MutFn[PointerEvent, Tuple[]] = l1[v3]
                  let v13: String = match v2 {
                    true => {
                      let v11: String = "on"
                      v11
                    }
                    false => {
                      let v12: String = "off"
                      v12
                    }
                  }
                  let v14: Html = escape(v13)
                  let v15: Html = concat(v14)
                  let v16: Html = f0(v10, v15)
                  v16
                }
                lambda l0[](
                  v5: Bool,
                ) -> Bool {
                  let v6: Bool = bool_not(v5)
                  v6
                }
                mut lambda l1[
                  v9: MutFn[Fn[Bool, Bool], Tuple[]],
                ](
                  v4: PointerEvent,
                ) -> Tuple[] {
                  let v7: Fn[Bool, Bool] = l0[]
                  let v8: Tuple[] = v9(v7)
                  v8
                }
                entrypoint body@e0() -> Html {
                  let v17: Html = island f1()
                  v17
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_a_let_pattern_to_reads_of_the_elements_and_fields_it_names() {
        check(
            indoc! {r#"
                record User { name: String, age: Int }
                page Test(user: User) {
                  state fn body() -> Html {
                    let (count, _) = create_state(0);
                    let ((n, _), User {name: _, age: a}) = ((count, true), user);
                    <p>{n.to_string()}{a.to_string()}</p>
                  }
                }
            "#},
            expect![[r#"
                state fn body@f0(
                  user@v0: User,
                ) -> Html {
                  let v1: Int = 0
                  let v2: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v1)
                  let v3: Int = tuple_index(v2, 0)
                  let v4: Bool = true
                  let v5: Tuple[Int, Bool] = (v3, v4)
                  let v6: Tuple[Tuple[Int, Bool], User] = (v5, v0)
                  let v7: Tuple[Int, Bool] = tuple_index(v6, 0)
                  let v8: Int = tuple_index(v7, 0)
                  let v9: User = tuple_index(v6, 1)
                  let v10: Int = v9.age
                  let v11: String = int_to_string(v8)
                  let v12: Html = escape(v11)
                  let v13: String = int_to_string(v10)
                  let v14: Html = escape(v13)
                  let v15: Html = concat(v12, v14)
                  let v16: Html = element("p", {}, v15)
                  v16
                }
                entrypoint body@e0(
                  user@v17: User,
                ) -> Html {
                  let v18: Html = island f0(v17)
                  v18
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_a_state_in_a_block_that_returns_a_lambda_that_renders_html() {
        check(
            indoc! {r#"
                page Test {
                  state fn body() -> Html {
                    let row = {
                      let (shown, set_shown) = create_state(false);
                      |label: String| <li on:click={mut |_| set_shown(|_| !shown)}>{label}</li>
                    };
                    <ul>{row("a")}{row("b")}</ul>
                  }
                }
            "#},
            expect![[r#"
                state fn body@f0() -> Html {
                  let v0: Bool = false
                  let v1: Tuple[Bool, MutFn[Fn[Bool, Bool], Tuple[]]] = state(v0)
                  let v2: Bool = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Bool, Bool], Tuple[]] = tuple_index(v1, 1)
                  let v19: Fn[String, Html] = l2[v2, v3]
                  let v20: String = "a"
                  let v21: Html = v19(v20)
                  let v22: String = "b"
                  let v23: Html = v19(v22)
                  let v24: Html = concat(v21, v23)
                  let v25: Html = element("ul", {}, v24)
                  v25
                }
                lambda l0[
                  v8: Bool,
                ](
                  v6: Bool,
                ) -> Bool {
                  let v7: Bool = bool_not(v8)
                  v7
                }
                mut lambda l1[
                  v11: Bool,
                  v12: MutFn[Fn[Bool, Bool], Tuple[]],
                ](
                  v5: PointerEvent,
                ) -> Tuple[] {
                  let v9: Fn[Bool, Bool] = l0[v11]
                  let v10: Tuple[] = v12(v9)
                  v10
                }
                lambda l2[
                  v17: Bool,
                  v18: MutFn[Fn[Bool, Bool], Tuple[]],
                ](
                  v4: String,
                ) -> Html {
                  let v13: MutFn[PointerEvent, Tuple[]] = l1[v17, v18]
                  let v14: Html = escape(v4)
                  let v15: Html = concat(v14)
                  let v16: Html = element("li", {}, v15) on_click v13
                  v16
                }
                entrypoint body@e0() -> Html {
                  let v26: Html = island f0()
                  v26
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_mut_functions_assignments_and_reads_of_states_in_what_mutates() {
        check(
            indoc! {r#"
                mut fn twice(press: MutFn[Tuple[]]) -> Tuple[] {
                  press();
                  press()
                }
                page Test() {
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
                    let rendered = count;
                    <button on:click={mut |_| {
                      twice(mut || set_count(|old| old + rendered));
                      match count > 9 {true => set_count(|_| 0), false => ()}
                    }}>{count.to_string()}</button>
                  }
                }
            "#},
            expect![[r#"
                mut fn twice@f0(
                  press@v30: MutFn[Tuple[]],
                ) -> Tuple[] {
                  let v31: Tuple[] = v30()
                  let v32: Tuple[] = v30()
                  v32
                }
                state fn body@f1() -> Html {
                  let v0: Int = 0
                  let v1: Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] = state(v0)
                  let v2: Int = tuple_index(v1, 0)
                  let v3: MutFn[Fn[Int, Int], Tuple[]] = tuple_index(v1, 1)
                  let v24: MutFn[PointerEvent, Tuple[]] = l3[v2, v3]
                  let v25: String = int_to_string(v2)
                  let v26: Html = escape(v25)
                  let v27: Html = concat(v26)
                  let v28: Html = element("button", {}, v27) on_click v24
                  v28
                }
                lambda l0[
                  v7: Int,
                ](
                  v5: Int,
                ) -> Int {
                  let v6: Int = int_add(v5, v7)
                  v6
                }
                mut lambda l1[
                  v10: Int,
                  v11: MutFn[Fn[Int, Int], Tuple[]],
                ]() -> Tuple[] {
                  let v8: Fn[Int, Int] = l0[v10]
                  let v9: Tuple[] = v11(v8)
                  v9
                }
                lambda l2[](
                  v16: Int,
                ) -> Int {
                  let v17: Int = 0
                  v17
                }
                mut lambda l3[
                  v22: Int,
                  v23: MutFn[Fn[Int, Int], Tuple[]],
                ](
                  v4: PointerEvent,
                ) -> Tuple[] {
                  let v12: MutFn[Tuple[]] = l1[v22, v23]
                  let v13: Tuple[] = f0(v12)
                  let v14: Int = 9
                  let v15: Bool = int_lt(v14, v22)
                  let v21: Tuple[] = match v15 {
                    true => {
                      let v18: Fn[Int, Int] = l2[]
                      let v19: Tuple[] = v23(v18)
                      v19
                    }
                    false => {
                      let v20: Tuple[] = ()
                      v20
                    }
                  }
                  v21
                }
                entrypoint body@e0() -> Html {
                  let v29: Html = island f1()
                  v29
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_the_checked_of_an_input_apart_from_its_attributes() {
        check(
            indoc! {r#"
                fn Field(...rest: Omit[HtmlInputParams, "type"]) -> Html {
                  <input type="checkbox" ...rest/>
                }
                page Test(done: Bool) {
                  fn body() -> Html {
                    <>
                      <input type="checkbox" checked={done} disabled={done}/>
                      <Field checked={true}/>
                      <button disabled={done}></button>
                    </>
                  }
                }
            "#},
            expect![[r#"
                fn Field@f0(
                  checked@v8: Bool,
                ) -> Html {
                  let v9: String = "checkbox"
                  let v10: Html = element("input", {type: v9}) checked v8
                  v10
                }
                entrypoint body@e0(
                  done@v0: Bool,
                ) -> Html {
                  let v1: String = "checkbox"
                  let v2: Html = element("input", {type: v1, disabled: v0}) checked v0
                  let v3: Bool = true
                  let v4: Html = f0(v3)
                  let v5: Html = concat()
                  let v6: Html = element("button", {disabled: v0}, v5)
                  let v7: Html = concat(v2, v4, v6)
                  v7
                }
                page Test: e0
            "#]],
        );
    }

    #[test]
    fn should_compile_the_value_of_an_input_apart_from_its_attributes() {
        check(
            indoc! {r#"
                fn Field(...rest: Omit[HtmlInputParams, "class"]) -> Html {
                  <input class="a" ...rest/>
                }
                page Test() {
                  fn body() -> Html {
                    <>
                      <input value="A" id="c"/>
                      <Field value="B"/>
                      <input/>
                    </>
                  }
                }
            "#},
            expect![[r#"
                fn Field@f0(
                  value@v7: String,
                ) -> Html {
                  let v8: String = "a"
                  let v9: Html = element("input", {class: v8}) value v7
                  v9
                }
                entrypoint body@e0() -> Html {
                  let v0: String = "A"
                  let v1: String = "c"
                  let v2: Html = element("input", {id: v1}) value v0
                  let v3: String = "B"
                  let v4: Html = f0(v3)
                  let v5: Html = element("input", {})
                  let v6: Html = concat(v2, v4, v5)
                  v6
                }
                page Test: e0
            "#]],
        );
    }
}
