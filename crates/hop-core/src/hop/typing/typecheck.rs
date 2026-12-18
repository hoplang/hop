use super::{DataType, Modifier, Type, TypeHead, TypedExpr};
use crate::asset_reference::AssetReference;
use crate::definition_link::DefinitionLink;
use crate::document::{CheapString, DocumentRange};
use crate::document_id::DocumentId;
use crate::hop::parsing::{
    ParsedBlock, ParsedDeclaration, ParsedEnumDeclaration, ParsedExpr, ParsedFunctionDeclaration,
    ParsedImplDeclaration, ParsedImportDeclaration, ParsedMarkup, ParsedModifier, ParsedModule,
    ParsedPageDeclaration, ParsedParameter, ParsedPattern, ParsedRecordDeclaration, ParsedRow,
    ParsedType, ParsedTypeParam,
};
use crate::hop::typing::context::Context;
use crate::hop::typing::export::Export;
use crate::hop::typing::prelude::Primitive;
use crate::hop::typing::resolve_type::{resolve_data_type, resolve_type};
use crate::hop::typing::rest_spread::{
    EnclosingRest, collect_spreads, pair_rest_spread, resolve_rest_rows,
};
use crate::hop::typing::surroundings::{Mode, Position, Surroundings};
use crate::hop::typing::type_env::{
    FunctionSignature, Name, NameKind, ParamEntry, Row, Tail, TypeEnv,
};
use crate::hop::typing::type_error::{Target, TypeError, TypeErrorKind, TypeMismatchContext};
use crate::hop::typing::type_registry::{
    AssociatedFunction, EnumVariant, RecordField, TypeDef, TypeRegistry,
};
use crate::hop::typing::typecheck_expr::{typecheck_block, typecheck_expr};
use crate::hop::typing::typed_module::{
    TypedFunctionDeclaration, TypedModule, TypedPageDeclaration, TypedPageMember, TypedParameter,
};
use crate::hop::typing::variable_scope::{FunctionScopeEntry, ScopeEntry, VariableScope};
use crate::hover_annotation::HoverAnnotation;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::collections::{HashMap, HashSet};

pub fn typecheck(
    modules: &[(&DocumentId, &ParsedModule)],
    exports: &mut HashMap<DocumentId, HashMap<CheapString, Export>>,
    registry: &mut TypeRegistry,
    typed_modules: &mut HashMap<DocumentId, TypedModule>,
    errors: &mut HashMap<DocumentId, Vec<TypeError>>,
    annotations: &mut HashMap<DocumentId, Vec<HoverAnnotation>>,
    definition_links: &mut HashMap<DocumentId, Vec<DefinitionLink>>,
    asset_references: &mut HashMap<DocumentId, Vec<AssetReference>>,
) {
    for &(document_id, module) in modules {
        let module_errors = errors.entry(document_id.clone()).or_default();
        let module_annotations = annotations.entry(document_id.clone()).or_default();
        let module_definition_links = definition_links.entry(document_id.clone()).or_default();
        let module_asset_references = asset_references.entry(document_id.clone()).or_default();

        module_errors.clear();
        module_annotations.clear();
        module_definition_links.clear();
        module_asset_references.clear();
        registry.remove_module(document_id);

        let typed_module = typecheck_module(
            document_id,
            module,
            exports,
            registry,
            module_errors,
            module_annotations,
            module_definition_links,
            module_asset_references,
        );
        typed_modules.insert(document_id.clone(), typed_module);

        if modules.len() > 1 {
            module_errors.clear();
            for import_node in module.import_declarations() {
                module_errors.push(TypeError::import_cycle(
                    document_id.as_str(),
                    &import_node.module_name.to_string(),
                    &modules
                        .iter()
                        .map(|(id, _)| id.as_str().to_string())
                        .collect::<Vec<_>>(),
                    import_node.path_range.clone(),
                ));
            }
        }
    }
}

fn typecheck_module(
    document_id: &DocumentId,
    parsed_module: &ParsedModule,
    exports: &mut HashMap<DocumentId, HashMap<CheapString, Export>>,
    registry: &mut TypeRegistry,
    errors: &mut Vec<TypeError>,
    annotations: &mut Vec<HoverAnnotation>,
    definition_links: &mut Vec<DefinitionLink>,
    asset_references: &mut Vec<AssetReference>,
) -> TypedModule {
    let mut module_exports: HashMap<CheapString, Export> = HashMap::new();

    let mut typed_pages = Vec::new();

    // Phase 1
    //
    // Register all names in document order. A module has one namespace, so
    // a type, a page and a function cannot share a name. Duplicates are
    // reported at the second occurrence.
    let mut names: HashMap<CheapString, Name> = HashMap::new();
    let mut imported_functions: HashMap<CheapString, FunctionSignature> = HashMap::new();
    if *document_id != DocumentId::Prelude {
        for (name, export) in exports.get(&DocumentId::Prelude).into_iter().flatten() {
            let kind = match export {
                Export::Type { is_pub: true, .. } => NameKind::Type(DataType::Named {
                    module: DocumentId::Prelude,
                    name: TypeName::new(name.clone())
                        .expect("an exported type has a valid type name"),
                }),
                Export::Function {
                    signature,
                    is_pub: true,
                    ..
                } => {
                    imported_functions.insert(name.clone(), signature.clone());
                    NameKind::Function
                }
                Export::Type { is_pub: false, .. } | Export::Function { is_pub: false, .. } => {
                    continue;
                }
            };
            names.insert(
                name.clone(),
                Name {
                    kind,
                    definition_range: export.definition_range().clone(),
                    import_range: None,
                },
            );
        }
    }
    for decl in parsed_module.declarations() {
        let (name, name_range, kind, export) = match decl {
            ParsedDeclaration::Import(import) => {
                let ParsedImportDeclaration {
                    module_name: imported_module,
                    name_range: imported_name_range,
                    name: imported_name,
                    path_range: import_path_range,
                    import_range,
                } = import;
                let imported_name = &imported_name.to_cheap_string();
                let Some(imported_module_exports) = exports.get(&imported_module.document_id())
                else {
                    errors.push(TypeError::new(
                        TypeErrorKind::ModuleNotFound {
                            module: imported_module.clone(),
                        },
                        import_path_range.clone(),
                    ));
                    continue;
                };
                let Some(export) = imported_module_exports.get(imported_name) else {
                    errors.push(TypeError::new(
                        TypeErrorKind::UndeclaredName {
                            module: imported_module.clone(),
                            name: imported_name.clone(),
                        },
                        imported_name_range.clone(),
                    ));
                    continue;
                };
                if !export.is_pub() {
                    errors.push(TypeError::new(
                        TypeErrorKind::NotPublic {
                            module: imported_module.clone(),
                            name: imported_name.clone(),
                        },
                        imported_name_range.clone(),
                    ));
                    continue;
                }
                definition_links.push(DefinitionLink {
                    use_range: imported_name_range.clone(),
                    definition_range: export.definition_range().clone(),
                });
                if names.contains_key(imported_name) {
                    errors.push(TypeError::new(
                        TypeErrorKind::NameIsAlreadyDefined {
                            name: imported_name.clone(),
                        },
                        imported_name_range.clone(),
                    ));
                    continue;
                }
                let kind = match export {
                    Export::Type { .. } => NameKind::Type(DataType::Named {
                        module: imported_module.document_id(),
                        name: TypeName::new(imported_name.clone())
                            .expect("an exported type has a valid type name"),
                    }),
                    Export::Function { signature, .. } => {
                        imported_functions.insert(imported_name.clone(), signature.clone());
                        NameKind::Function
                    }
                };
                names.insert(
                    imported_name.clone(),
                    Name {
                        kind,
                        definition_range: export.definition_range().clone(),
                        import_range: Some(import_range.clone()),
                    },
                );
                continue;
            }
            ParsedDeclaration::Record(ParsedRecordDeclaration {
                type_name,
                type_name_range,
                pub_range,
                ..
            })
            | ParsedDeclaration::Enum(ParsedEnumDeclaration {
                type_name,
                type_name_range,
                pub_range,
                ..
            }) => (
                type_name.to_cheap_string(),
                type_name_range,
                NameKind::Type(DataType::Named {
                    module: document_id.clone(),
                    name: type_name.clone(),
                }),
                Some(Export::Type {
                    definition_range: type_name_range.clone(),
                    is_pub: pub_range.is_some(),
                }),
            ),
            ParsedDeclaration::Impl(_) => continue,
            ParsedDeclaration::Page(page) => (
                page.name.to_cheap_string(),
                &page.name_range,
                NameKind::Page,
                None,
            ),
            // Functions are exported once their signatures have settled.
            ParsedDeclaration::Function(function) => (
                function.name.to_cheap_string(),
                &function.name_range,
                NameKind::Function,
                None,
            ),
        };
        if names.contains_key(&name) {
            errors.push(TypeError::new(
                TypeErrorKind::NameIsAlreadyDefined { name },
                name_range.clone(),
            ));
            continue;
        }
        if let Some(export) = export {
            module_exports.insert(name.clone(), export);
        }
        names.insert(
            name,
            Name {
                kind,
                definition_range: name_range.clone(),
                import_range: None,
            },
        );
    }

    // Phase 2
    //
    // Resolve type definitions.
    for record in parsed_module.record_declarations() {
        typecheck_record_declaration(
            record,
            document_id,
            &names,
            registry,
            errors,
            definition_links,
        );
    }
    for enum_decl in parsed_module.enum_declarations() {
        typecheck_enum_declaration(
            enum_decl,
            document_id,
            &names,
            registry,
            errors,
            definition_links,
        );
    }

    // Phase 3
    //
    // Register signatures and resolve rest spreads.
    let page_members = parsed_module
        .page_declarations()
        .flat_map(|page| page.members());
    let in_prelude = *document_id == DocumentId::Prelude;
    for function in parsed_module.function_declarations().chain(page_members) {
        let primitive = match in_prelude {
            true => Primitive::of_function(function.name.as_str()),
            false => None,
        };
        if function.body.is_none() && primitive.is_none() {
            errors.push(TypeError::new(
                TypeErrorKind::FunctionWithoutBody {
                    name: function.name.clone(),
                },
                function.name_range.clone(),
            ));
        }
    }
    let mut pending_functions = Vec::new();
    for function in parsed_module.function_declarations() {
        pending_functions.extend(create_function_signature(
            function,
            None,
            &[],
            &names,
            registry,
            errors,
            annotations,
            definition_links,
            asset_references,
        ));
    }
    let mut pending_associated = Vec::new();
    for implementation in parsed_module.impl_declarations() {
        let ParsedImplDeclaration {
            type_params,
            target,
            functions,
            ..
        } = implementation;
        if let ([first, ..], [.., last], false) =
            (type_params.as_slice(), type_params.as_slice(), in_prelude)
        {
            errors.push(TypeError::new(
                TypeErrorKind::ImplWithTypeParameters,
                first.range.clone().to(last.range.clone()),
            ));
            continue;
        }
        let mut names = names.clone();
        for ParsedTypeParam { name, range, bound } in type_params {
            names.insert(
                name.to_cheap_string(),
                Name {
                    kind: NameKind::Type(DataType::Param(name.clone(), *bound)),
                    definition_range: range.clone(),
                    import_range: None,
                },
            );
        }
        let Some(self_type) = resolve_data_type(target, &names, definition_links, errors) else {
            continue;
        };
        let owner = match &self_type {
            DataType::Named { module, name } if module == document_id => TypeHead::Named {
                module: module.clone(),
                name: name.clone(),
            },
            DataType::Int if in_prelude => TypeHead::Int,
            DataType::Float if in_prelude => TypeHead::Float,
            DataType::String if in_prelude => TypeHead::String,
            DataType::Bool if in_prelude => TypeHead::Bool,
            DataType::Array(_) if in_prelude => TypeHead::Array,
            DataType::Option(_) if in_prelude => TypeHead::Option,
            DataType::Named { .. }
            | DataType::Int
            | DataType::Float
            | DataType::String
            | DataType::Bool => {
                errors.push(TypeError::new(
                    TypeErrorKind::ImplOfForeignType { typ: self_type },
                    target.range().clone(),
                ));
                continue;
            }
            DataType::Array(_)
            | DataType::Option(_)
            | DataType::Tuple(_)
            | DataType::Function(_)
            | DataType::Param(..) => {
                errors.push(TypeError::new(
                    TypeErrorKind::ImplOfUnnamedType { typ: self_type },
                    target.range().clone(),
                ));
                continue;
            }
        };
        for function in functions {
            if registry
                .associated_function(&owner, &function.name)
                .is_some()
            {
                errors.push(TypeError::new(
                    TypeErrorKind::NameIsAlreadyDefined {
                        name: CheapString::new(format!("{owner}::{}", function.name.as_str())),
                    },
                    function.name_range.clone(),
                ));
                continue;
            }
            let primitive = match (&function.body, in_prelude) {
                (None, true) => Primitive::of(&owner, function.name.as_str()),
                _ => None,
            };
            if function.body.is_none() && primitive.is_none() {
                errors.push(TypeError::new(
                    TypeErrorKind::FunctionWithoutBody {
                        name: function.name.clone(),
                    },
                    function.name_range.clone(),
                ));
            }
            let pending = create_function_signature(
                function,
                Some((owner.clone(), self_type.clone())),
                type_params,
                &names,
                registry,
                errors,
                annotations,
                definition_links,
                asset_references,
            );
            registry.insert_associated_function(
                owner.clone(),
                function.name.clone(),
                AssociatedFunction {
                    signature: pending.as_ref().map(|pending| pending.signature.clone()),
                    definition_range: function.name_range.clone(),
                    is_pub: function.pub_range.is_some(),
                    is_method: function.receiver.is_some(),
                    primitive,
                },
            );
            pending_associated.extend(pending);
        }
    }

    let mut declared = imported_functions;
    for pending in &pending_functions {
        let function = pending.function;
        // The first declaration owns the name, Phase 1 reported the rest.
        if names[function.name.as_str()].definition_range == function.name_range {
            declared.insert(function.name.to_cheap_string(), pending.signature.clone());
        }
    }
    // Pair each function's rest parameter with the spread that forwards it.
    // This is purely syntactic, so it runs before any signature is settled.
    for function in parsed_module.function_declarations() {
        let mut spreads = Vec::new();
        if let Some(body) = &function.body {
            body.for_each_child(&mut |child| collect_spreads(child, &mut spreads));
        }
        pair_rest_spread(
            function
                .rest_param
                .as_ref()
                .map(|rest| (&function.name, (&rest.name, &rest.range))),
            spreads,
            errors,
        );
    }
    // Pages cannot declare a rest, so every spread in their bodies fails to
    // name one.
    for page in parsed_module.page_declarations() {
        let mut spreads = Vec::new();
        for member in page.members() {
            if let Some(body) = &member.body {
                body.for_each_child(&mut |child| collect_spreads(child, &mut spreads));
            }
        }
        pair_rest_spread(None, spreads, errors);
    }
    for implementation in parsed_module.impl_declarations() {
        for function in &implementation.functions {
            let mut spreads = Vec::new();
            if let Some(body) = &function.body {
                body.for_each_child(&mut |child| collect_spreads(child, &mut spreads));
            }
            pair_rest_spread(None, spreads, errors);
        }
    }
    let owned_functions: Vec<&ParsedFunctionDeclaration> = parsed_module
        .function_declarations()
        .filter(|function| names[function.name.as_str()].definition_range == function.name_range)
        .collect();
    let (settled, mut rest_bases) = resolve_rest_rows(
        &owned_functions,
        &declared,
        &names,
        errors,
        definition_links,
    );
    for pending in &mut pending_functions {
        let function = pending.function;
        if names[function.name.as_str()].definition_range == function.name_range {
            pending.rest_base = rest_bases.remove(function.name.as_str());
        }
    }
    let type_env = TypeEnv { names };
    for function in parsed_module.function_declarations() {
        let name = function.name.as_str();
        if type_env.names[name].definition_range != function.name_range {
            continue;
        }
        // A function whose signature failed to resolve owns its name but has
        // nothing to export.
        let Some(signature) = settled.get(name) else {
            continue;
        };
        module_exports.insert(
            function.name.to_cheap_string(),
            Export::Function {
                signature: signature.clone(),
                definition_range: function.name_range.clone(),
                is_pub: function.pub_range.is_some(),
            },
        );
    }

    // Phase 4
    //
    // Typecheck bodies. Every function the module declares or imports is in
    // scope in each of them, beneath its variables.
    let mut scope = VariableScope::new(
        type_env
            .names
            .iter()
            .filter(|(_, entry)| matches!(entry.kind, NameKind::Function))
            .map(|(name, entry)| {
                let function = FunctionScopeEntry {
                    signature: settled.get(name).cloned(),
                    range: entry.definition_range.clone(),
                };
                (name.clone(), function)
            })
            .collect(),
    );
    let mut surroundings = Surroundings::new(Mode::Outside(Position::PureFn));
    let mut generic_calls = Vec::new();
    let mut cx = Context {
        type_env: &type_env,
        registry,
        enclosing_rest: None,
        scope: &mut scope,
        surroundings: &mut surroundings,
        generic_calls: &mut generic_calls,
        errors,
        annotations,
        definition_links,
        asset_references,
    };
    let mut typed_function_declarations = Vec::new();
    let mut calls_passing_type_params = Vec::new();
    for pending in pending_functions.into_iter().chain(pending_associated) {
        let caller = (pending.owner.clone(), pending.function.name.clone());
        typed_function_declarations.extend(typecheck_function_body(pending, &mut cx));
        for call in std::mem::take(cx.generic_calls) {
            if call.module != *document_id {
                continue;
            }
            let mut passes_type_params = false;
            let mut grown = None;
            for (param, argument) in call.type_args {
                let mut params_of_argument = Vec::new();
                argument.collect_params(&mut params_of_argument);
                if params_of_argument.is_empty() {
                    continue;
                }
                passes_type_params = true;
                if grown.is_none() && !matches!(argument, DataType::Param(..)) {
                    grown = Some((param, argument));
                }
            }
            if passes_type_params {
                calls_passing_type_params.push((
                    caller.clone(),
                    (call.owner, call.name),
                    grown,
                    call.range,
                ));
            }
        }
    }
    for (caller, callee, grown, range) in &calls_passing_type_params {
        let Some((param, argument)) = grown else {
            continue;
        };
        let mut reached = vec![callee];
        let mut next = 0;
        while let Some(function) = reached.get(next).copied() {
            for (from, to, _, _) in &calls_passing_type_params {
                if from == function && !reached.contains(&to) {
                    reached.push(to);
                }
            }
            next += 1;
        }
        if reached.contains(&caller) {
            cx.errors.push(TypeError::new(
                TypeErrorKind::RecursionGrowsTypeArgument {
                    callee: callee.1.clone(),
                    param: param.clone(),
                    argument: argument.clone(),
                },
                range.clone(),
            ));
        }
    }
    typed_function_declarations.sort_by(|a, b| {
        a.owner
            .cmp(&b.owner)
            .then_with(|| a.name.as_str().cmp(b.name.as_str()))
    });
    for page in parsed_module.page_declarations() {
        typed_pages.push(typecheck_page_declaration(page, &mut cx));
    }

    // Phase 5
    //
    // Check for unused imports. A name counts as used wherever it is written,
    // whether or not it resolved.
    let referenced = referenced_names(parsed_module);
    for (name, entry) in &type_env.names {
        let Some(import_range) = &entry.import_range else {
            continue;
        };
        if referenced.contains(name) {
            continue;
        }
        errors.push(TypeError::new(
            TypeErrorKind::UnusedImport {
                import_name: name.clone(),
            },
            import_range.clone(),
        ));
    }

    exports.insert(document_id.clone(), module_exports);

    TypedModule::new(typed_pages, typed_function_declarations)
}

fn typecheck_record_declaration(
    record: &ParsedRecordDeclaration,
    document_id: &DocumentId,
    names: &HashMap<CheapString, Name>,
    registry: &mut TypeRegistry,
    errors: &mut Vec<TypeError>,
    definition_links: &mut Vec<DefinitionLink>,
) {
    let ParsedRecordDeclaration {
        type_name,
        type_name_range,
        fields,
        ..
    } = record;

    let mut typed_fields = Vec::new();

    for field in fields {
        let Some(resolved_type) =
            resolve_data_type(&field.field_type, names, definition_links, errors)
        else {
            continue;
        };
        typed_fields.push(RecordField {
            name: field.name.clone(),
            typ: resolved_type,
        });
    }

    registry.insert(
        document_id.clone(),
        type_name.clone(),
        TypeDef::Record {
            fields: typed_fields,
        },
    );

    definition_links.push(DefinitionLink {
        use_range: type_name_range.clone(),
        definition_range: type_name_range.clone(),
    });
}

fn typecheck_enum_declaration(
    enum_decl: &ParsedEnumDeclaration,
    document_id: &DocumentId,
    names: &HashMap<CheapString, Name>,
    registry: &mut TypeRegistry,
    errors: &mut Vec<TypeError>,
    definition_links: &mut Vec<DefinitionLink>,
) {
    let ParsedEnumDeclaration {
        type_name,
        type_name_range,
        variants,
        ..
    } = enum_decl;

    let mut typed_variants = Vec::new();

    for variant in variants {
        let mut typed_fields = Vec::new();
        for field in &variant.fields {
            let Some(resolved_type) =
                resolve_data_type(&field.field_type, names, definition_links, errors)
            else {
                continue;
            };
            typed_fields.push(RecordField {
                name: field.name.clone(),
                typ: resolved_type,
            });
        }
        typed_variants.push(EnumVariant {
            name: variant.name.clone(),
            fields: typed_fields,
        });
    }

    registry.insert(
        document_id.clone(),
        type_name.clone(),
        TypeDef::Enum {
            variants: typed_variants,
        },
    );

    definition_links.push(DefinitionLink {
        use_range: type_name_range.clone(),
        definition_range: type_name_range.clone(),
    });
}

fn typecheck_fallback_value(
    param: &ParsedParameter,
    param_type: &Type,
    type_env: &TypeEnv,
    registry: &TypeRegistry,
    errors: &mut Vec<TypeError>,
    annotations: &mut Vec<HoverAnnotation>,
    definition_links: &mut Vec<DefinitionLink>,
    asset_references: &mut Vec<AssetReference>,
) -> Option<TypedExpr> {
    let fallback_expr = param.fallback_value.as_ref()?;
    if !fallback_expr.is_constant() {
        errors.push(TypeError::new(
            TypeErrorKind::FallbackValueMustBeConstant {},
            fallback_expr.range().clone(),
        ));
        return None;
    }
    // Use a fresh variable scope, fallback values are constant and can't
    // reference anything from the environment. The only markup among the
    // constants is the empty fragment, which renders nothing.
    let mut scope = VariableScope::new(HashMap::new());
    let mut surroundings = Surroundings::new(Mode::Outside(Position::PureFn));
    let typed_fallback = typecheck_expr(
        fallback_expr,
        Some(param_type),
        &mut Context {
            type_env,
            registry,
            enclosing_rest: None,
            scope: &mut scope,
            surroundings: &mut surroundings,
            generic_calls: &mut Vec::new(),
            errors,
            annotations,
            definition_links,
            asset_references,
        },
    )?;
    let fallback_type = typed_fallback.typ();
    if fallback_type != *param_type {
        errors.push(TypeError::new(
            TypeErrorKind::TypeMismatch {
                context: TypeMismatchContext::FallbackValue,
                expected: param_type.clone(),
                found: fallback_type,
            },
            fallback_expr.range().clone(),
        ));
        return None;
    }
    Some(typed_fallback)
}

/// A declaration body is what the declaration renders, so it has to be a
/// `Html` already.
fn check_declaration_body(
    typed_body: Option<TypedExpr>,
    range: &DocumentRange,
    errors: &mut Vec<TypeError>,
) -> TypedExpr {
    let Some(typed_body) = typed_body else {
        return TypedExpr::HtmlConcat { parts: Vec::new() };
    };
    let found = typed_body.typ();
    if found != Type::HTML {
        errors.push(TypeError::new(
            TypeErrorKind::TypeMismatch {
                context: TypeMismatchContext::FunctionBody,
                expected: Type::HTML,
                found,
            },
            range.clone(),
        ));
        return TypedExpr::HtmlConcat { parts: Vec::new() };
    }
    typed_body
}

fn typecheck_page_declaration(
    page: &ParsedPageDeclaration,
    cx: &mut Context<'_>,
) -> TypedPageDeclaration {
    let ParsedPageDeclaration {
        params,
        head,
        body,
        name,
        ..
    } = page;

    let mut pushed_params = 0;
    let mut typed_params = Vec::new();
    let mut seen_param_names: HashSet<VarName> = HashSet::new();

    for param in params {
        if !seen_param_names.insert(param.var_name.clone()) {
            cx.errors.push(TypeError::new(
                TypeErrorKind::DuplicateParameter {
                    name: param.var_name.clone(),
                },
                param.var_name_range.clone(),
            ));
            continue;
        }

        let Some(param_type) = resolve_type(
            &param.var_type,
            &cx.type_env.names,
            cx.definition_links,
            cx.errors,
        ) else {
            continue;
        };

        if !matches!(&param_type, Type::Data(data) if cx.registry.is_storable(data)) {
            cx.errors.push(TypeError::new(
                TypeErrorKind::NotAllowedInPageParameter {
                    typ: param_type.clone(),
                },
                param.var_type.range().clone(),
            ));
        }

        cx.annotations.push(HoverAnnotation::VarName {
            range: param.var_name_range.clone(),
            typ: param_type.clone(),
            var_name: param.var_name.clone(),
        });
        if cx.scope.push(
            param.var_name.clone(),
            param_type.clone(),
            param.var_name_range.clone(),
            cx.errors,
        ) {
            pushed_params += 1;
        }

        typed_params.push(TypedParameter {
            var_name: param.var_name.clone(),
            var_type: param_type,
        });
    }

    let typed_head = head.as_ref().and_then(|head| {
        let block = head.body.as_ref()?;
        let outer = std::mem::replace(
            cx.surroundings,
            Surroundings::new(match head.modifier {
                Some((ParsedModifier::State, _)) => Mode::State,
                _ => Mode::Outside(Position::PureFn),
            }),
        );
        let typed = typecheck_block(block, None, cx);
        *cx.surroundings = outer;
        typed
    });
    let typed_body = body.body.as_ref().and_then(|block| {
        let outer = std::mem::replace(
            cx.surroundings,
            Surroundings::new(match body.modifier {
                Some((ParsedModifier::State, _)) => Mode::State,
                _ => Mode::Outside(Position::PureFn),
            }),
        );
        let typed = typecheck_block(block, None, cx);
        *cx.surroundings = outer;
        typed
    });

    for _ in 0..pushed_params {
        cx.scope.pop(cx.errors);
    }

    TypedPageDeclaration {
        name: name.clone(),
        params: typed_params,
        head: head.as_ref().map(|head| {
            let range = head
                .body
                .as_ref()
                .map_or(&head.name_range, |body| body.tail.range());
            TypedPageMember {
                modifier: match head.modifier {
                    Some((ParsedModifier::State, _)) => Modifier::State,
                    _ => Modifier::Pure,
                },
                body: check_declaration_body(typed_head, range, cx.errors),
            }
        }),
        body: TypedPageMember {
            modifier: match body.modifier {
                Some((ParsedModifier::State, _)) => Modifier::State,
                _ => Modifier::Pure,
            },
            body: check_declaration_body(
                typed_body,
                body.body
                    .as_ref()
                    .map_or(&body.name_range, |block| block.tail.range()),
                cx.errors,
            ),
        },
    }
}

struct PendingFunction<'a> {
    function: &'a ParsedFunctionDeclaration,
    owner: Option<TypeHead>,
    type_params: Vec<ParsedTypeParam>,
    resolved_params: Vec<(VarName, DocumentRange, Type)>,
    typed_params: Vec<TypedParameter>,
    signature: FunctionSignature,
    rest_base: Option<Target>,
}

fn create_function_signature<'a>(
    function: &'a ParsedFunctionDeclaration,
    owner: Option<(TypeHead, DataType)>,
    impl_type_params: &[ParsedTypeParam],
    names: &HashMap<CheapString, Name>,
    registry: &TypeRegistry,
    errors: &mut Vec<TypeError>,
    annotations: &mut Vec<HoverAnnotation>,
    definition_links: &mut Vec<DefinitionLink>,
    asset_references: &mut Vec<AssetReference>,
) -> Option<PendingFunction<'a>> {
    let mut resolved_params = Vec::new();
    let mut declared_params = Vec::new();
    let mut typed_params = Vec::new();
    let mut seen_param_names: HashSet<VarName> = HashSet::new();

    let mut type_env = TypeEnv {
        names: names.clone(),
    };
    let mut type_params_are_usable = true;
    for ParsedTypeParam { name, range, bound } in &function.type_params {
        if type_env.names.contains_key(name.as_str()) {
            errors.push(TypeError::new(
                TypeErrorKind::NameIsAlreadyDefined {
                    name: name.to_cheap_string(),
                },
                range.clone(),
            ));
            type_params_are_usable = false;
            continue;
        }
        type_env.names.insert(
            name.to_cheap_string(),
            Name {
                kind: NameKind::Type(DataType::Param(name.clone(), *bound)),
                definition_range: range.clone(),
                import_range: None,
            },
        );
    }
    let names = &type_env.names;
    let mut every_param_resolved = true;
    let mut params_of_required: Vec<TypeName> = Vec::new();

    if let Some(receiver_range) = &function.receiver {
        let Some((_, self_type)) = &owner else {
            unreachable!("a receiver belongs to a function of an impl");
        };
        let self_type = Type::Data(self_type.clone());
        self_type.collect_params(&mut params_of_required);
        annotations.push(HoverAnnotation::VarName {
            range: receiver_range.clone(),
            typ: self_type.clone(),
            var_name: VarName::self_value(),
        });
        resolved_params.push((
            VarName::self_value(),
            receiver_range.clone(),
            self_type.clone(),
        ));
        declared_params.push(ParamEntry {
            name: VarName::self_value(),
            typ: self_type.clone(),
            fallback: None,
        });
        typed_params.push(TypedParameter {
            var_name: VarName::self_value(),
            var_type: self_type,
        });
    }

    for param in &function.params {
        if !seen_param_names.insert(param.var_name.clone()) {
            errors.push(TypeError::new(
                TypeErrorKind::DuplicateParameter {
                    name: param.var_name.clone(),
                },
                param.var_name_range.clone(),
            ));
            continue;
        }

        let Some(param_type) = resolve_type(&param.var_type, names, definition_links, errors)
        else {
            every_param_resolved = false;
            continue;
        };

        let mut params_of_param = Vec::new();
        param_type.collect_params(&mut params_of_param);
        match &param.fallback_value {
            Some(fallback) if !params_of_param.is_empty() => {
                errors.push(TypeError::new(
                    TypeErrorKind::FallbackOfGenericParameter {
                        name: param.var_name.clone(),
                    },
                    fallback.range().clone(),
                ));
                type_params_are_usable = false;
                continue;
            }
            Some(_) => {}
            None => params_of_required.extend(params_of_param),
        }

        let typed_fallback_value = typecheck_fallback_value(
            param,
            &param_type,
            &type_env,
            registry,
            errors,
            annotations,
            definition_links,
            asset_references,
        );

        annotations.push(HoverAnnotation::VarName {
            range: param.var_name_range.clone(),
            typ: param_type.clone(),
            var_name: param.var_name.clone(),
        });

        resolved_params.push((
            param.var_name.clone(),
            param.var_name_range.clone(),
            param_type.clone(),
        ));
        declared_params.push(ParamEntry {
            name: param.var_name.clone(),
            typ: param_type.clone(),
            fallback: typed_fallback_value,
        });
        typed_params.push(TypedParameter {
            var_name: param.var_name.clone(),
            var_type: param_type,
        });
    }

    for ParsedTypeParam { name, range, .. } in impl_type_params.iter().chain(&function.type_params)
    {
        let is_declared = matches!(
            names.get(name.as_str()),
            Some(Name {
                kind: NameKind::Type(DataType::Param(..)),
                ..
            })
        );
        if !every_param_resolved {
            type_params_are_usable = false;
        } else if is_declared && !params_of_required.contains(name) {
            errors.push(TypeError::new(
                TypeErrorKind::TypeParameterNotInRequiredParameter { name: name.clone() },
                range.clone(),
            ));
            type_params_are_usable = false;
        }
    }

    let return_type = resolve_type(&function.return_type, names, definition_links, errors)?;
    if !type_params_are_usable {
        return None;
    }
    let modifier = Modifier::of(function.modifier.as_ref().map(|(m, _)| *m));
    if modifier == Modifier::Mut
        && !matches!(&return_type, Type::Data(result) if registry.is_storable(result))
    {
        errors.push(TypeError::new(
            TypeErrorKind::MutFunctionReturnsNonStorable {
                result: return_type,
            },
            function.return_type.range().clone(),
        ));
        return None;
    }
    if modifier == Modifier::Test && return_type != Type::UNIT {
        errors.push(TypeError::new(
            TypeErrorKind::TestReturnType,
            function.return_type.range().clone(),
        ));
        return None;
    }
    if return_type != Type::HTML
        && let Some((_, range, _)) = resolved_params
            .iter()
            .find(|(_, _, typ)| *typ == Type::HTML)
    {
        errors.push(TypeError::new(
            TypeErrorKind::HtmlParameterWithoutHtmlResult,
            range.clone(),
        ));
    }

    Some(PendingFunction {
        function,
        owner: owner.map(|(owner, _)| owner),
        type_params: impl_type_params
            .iter()
            .chain(&function.type_params)
            .cloned()
            .collect(),
        resolved_params,
        typed_params,
        rest_base: None,
        signature: FunctionSignature {
            modifier,
            type_params: impl_type_params
                .iter()
                .chain(&function.type_params)
                .map(|type_param| (type_param.name.clone(), type_param.bound))
                .collect(),
            declared: declared_params.len(),
            row: Row {
                fields: declared_params,
                tail: Tail::Closed,
            },
            return_type,
            rest_param: function.rest_param.as_ref().map(|rest| rest.name.clone()),
        },
    })
}

fn typecheck_function_body(
    pending: PendingFunction<'_>,
    cx: &mut Context<'_>,
) -> Option<TypedFunctionDeclaration> {
    let PendingFunction {
        function,
        owner,
        type_params,
        resolved_params,
        typed_params,
        signature,
        rest_base,
    } = pending;
    let ParsedFunctionDeclaration {
        name,
        name_range,
        rest_param,
        body,
        ..
    } = function;
    let return_type = signature.return_type;
    let modifier = signature.modifier;
    let Some(body) = body else {
        cx.definition_links.push(DefinitionLink {
            use_range: name_range.clone(),
            definition_range: name_range.clone(),
        });
        return None;
    };

    // The row of the settled signature holds the parameters the rest adds,
    // after the declared ones. A function that lost its name to an earlier
    // declaration has no settled signature of its own.
    let enclosing_rest = match (cx.scope.lookup(name.as_str()), rest_param, rest_base) {
        (
            Some(ScopeEntry::Function(FunctionScopeEntry {
                signature: Some(settled),
                range,
            })),
            Some(rest),
            Some(base),
        ) if range == name_range => Some(EnclosingRest {
            name: &rest.name,
            annotation: &rest.row,
            params: &function.params,
            base,
            row: Row {
                fields: settled.row.fields[settled.declared..].to_vec(),
                tail: settled.row.tail.clone(),
            },
        }),
        _ => None,
    };

    let mut pushed_params = 0;
    for (var_name, var_name_range, param_type) in &resolved_params {
        if cx.scope.push(
            var_name.clone(),
            param_type.clone(),
            var_name_range.clone(),
            cx.errors,
        ) {
            pushed_params += 1;
        }
    }

    let mut body_type_env = cx.type_env.clone();
    for ParsedTypeParam { name, range, bound } in type_params {
        body_type_env.names.insert(
            name.to_cheap_string(),
            Name {
                kind: NameKind::Type(DataType::Param(name, bound)),
                definition_range: range,
                import_range: None,
            },
        );
    }

    let outer = std::mem::replace(
        cx.surroundings,
        Surroundings::new(match modifier {
            Modifier::Pure => Mode::Outside(Position::PureFn),
            Modifier::State => Mode::State,
            Modifier::Mut => Mode::Outside(Position::MutFn),
            Modifier::Test => Mode::Outside(Position::TestFn),
        }),
    );
    let typed_body = typecheck_block(
        body,
        Some(&return_type),
        &mut Context {
            type_env: &body_type_env,
            registry: cx.registry,
            enclosing_rest: enclosing_rest.as_ref(),
            scope: cx.scope,
            surroundings: cx.surroundings,
            generic_calls: cx.generic_calls,
            errors: cx.errors,
            annotations: cx.annotations,
            definition_links: cx.definition_links,
            asset_references: cx.asset_references,
        },
    );
    *cx.surroundings = outer;

    for _ in 0..pushed_params {
        cx.scope.pop(cx.errors);
    }

    cx.definition_links.push(DefinitionLink {
        use_range: name_range.clone(),
        definition_range: name_range.clone(),
    });

    let mut typed_params = typed_params;
    typed_params.extend(
        enclosing_rest
            .iter()
            .flat_map(|rest| &rest.row.fields)
            .map(|param| TypedParameter {
                var_name: param.name.clone(),
                var_type: param.typ.clone(),
            }),
    );

    let typed_body = typed_body?;
    let body_type = typed_body.typ();
    if body_type != return_type {
        cx.errors.push(TypeError::new(
            TypeErrorKind::TypeMismatch {
                context: TypeMismatchContext::FunctionBody,
                expected: return_type.clone(),
                found: body_type,
            },
            body.tail.range().clone(),
        ));
    }

    Some(TypedFunctionDeclaration {
        modifier,
        owner,
        name: name.clone(),
        params: typed_params,
        rest_param: rest_param.as_ref().map(|rest| rest.name.clone()),
        return_type,
        body: typed_body,
    })
}

/// Every name written in the module, whether or not it resolves: in type
/// positions, record and enum expressions, patterns, calls and markup calls.
fn referenced_names(parsed_module: &ParsedModule) -> HashSet<CheapString> {
    let mut names = HashSet::new();
    for decl in parsed_module.declarations() {
        match decl {
            ParsedDeclaration::Import(_) => {}
            ParsedDeclaration::Record(record) => {
                for field in &record.fields {
                    collect_names_in_type(&field.field_type, &mut names);
                }
            }
            ParsedDeclaration::Enum(enum_decl) => {
                for variant in &enum_decl.variants {
                    for field in &variant.fields {
                        collect_names_in_type(&field.field_type, &mut names);
                    }
                }
            }
            ParsedDeclaration::Page(page) => {
                for param in &page.params {
                    collect_names_in_type(&param.var_type, &mut names);
                }
                for body in page.members().filter_map(|member| member.body.as_ref()) {
                    collect_names_in_block(body, &mut names);
                }
            }
            ParsedDeclaration::Function(_) => {}
            ParsedDeclaration::Impl(implementation) => {
                collect_names_in_type(&implementation.target, &mut names);
            }
        }
    }
    let associated_functions = parsed_module
        .impl_declarations()
        .flat_map(|implementation| &implementation.functions);
    for function in parsed_module
        .function_declarations()
        .chain(associated_functions)
    {
        for param in &function.params {
            collect_names_in_type(&param.var_type, &mut names);
            if let Some(fallback) = &param.fallback_value {
                collect_names_in_expr(fallback, &mut names);
            }
        }
        if let Some(rest) = &function.rest_param
            && let ParsedRow::Params { function, .. } = rest.row.base()
        {
            names.insert(function.to_cheap_string());
        }
        collect_names_in_type(&function.return_type, &mut names);
        if let Some(body) = &function.body {
            collect_names_in_block(body, &mut names);
        }
    }
    names
}

fn collect_names_in_type(parsed_type: &ParsedType, out: &mut HashSet<CheapString>) {
    match parsed_type {
        ParsedType::Named { name, .. } => {
            out.insert(name.to_cheap_string());
        }
        ParsedType::Option { element, .. } | ParsedType::Array { element, .. } => {
            collect_names_in_type(element, out);
        }
        ParsedType::Tuple { elements, .. } => {
            for element in elements {
                collect_names_in_type(element, out);
            }
        }
        ParsedType::Function {
            parameters, result, ..
        } => {
            for parameter in parameters {
                collect_names_in_type(parameter, out);
            }
            collect_names_in_type(result, out);
        }
        ParsedType::String { .. }
        | ParsedType::Bool { .. }
        | ParsedType::Int { .. }
        | ParsedType::Float { .. }
        | ParsedType::Html { .. } => {}
    }
}

fn collect_names_in_block(block: &ParsedBlock, out: &mut HashSet<CheapString>) {
    for binding in block.let_bindings() {
        collect_names_in_pattern(&binding.pattern, out);
        if let Some(var_type) = &binding.var_type {
            collect_names_in_type(var_type, out);
        }
    }
    block.for_each_child(&mut |child| collect_names_in_expr(child, out));
}

fn collect_names_in_expr(expr: &ParsedExpr, out: &mut HashSet<CheapString>) {
    match expr {
        ParsedExpr::Record { type_name, .. }
        | ParsedExpr::Enum { type_name, .. }
        | ParsedExpr::AssociatedCall { type_name, .. } => {
            out.insert(type_name.to_cheap_string());
        }
        ParsedExpr::Match { arms, .. } => {
            for arm in arms {
                collect_names_in_pattern(&arm.pattern, out);
            }
        }
        ParsedExpr::Call { name, .. } => {
            out.insert(name.to_cheap_string());
        }
        ParsedExpr::Markup { markup } => collect_names_in_markup(markup, out),
        ParsedExpr::For { pattern, body, .. } => {
            collect_names_in_pattern(pattern, out);
            for binding in body.let_bindings() {
                collect_names_in_pattern(&binding.pattern, out);
                if let Some(var_type) = &binding.var_type {
                    collect_names_in_type(var_type, out);
                }
            }
        }
        ParsedExpr::Block { block } => return collect_names_in_block(block, out),
        ParsedExpr::Lambda {
            params,
            return_type,
            ..
        } => {
            for param in params {
                collect_names_in_pattern(&param.pattern, out);
            }
            for var_type in params
                .iter()
                .filter_map(|param| param.var_type.as_ref())
                .chain(return_type.as_deref())
            {
                collect_names_in_type(var_type, out);
            }
        }
        _ => {}
    }
    expr.for_each_child(&mut |child| collect_names_in_expr(child, out));
}

fn collect_names_in_markup(markup: &ParsedMarkup, out: &mut HashSet<CheapString>) {
    if let ParsedMarkup::Call { function_name, .. } = markup {
        out.insert(function_name.to_cheap_string());
    }
    for expr in markup.expressions() {
        collect_names_in_expr(expr, out);
    }
    for child in markup.children() {
        collect_names_in_markup(child, out);
    }
}

fn collect_names_in_pattern(pattern: &ParsedPattern, out: &mut HashSet<CheapString>) {
    match pattern {
        ParsedPattern::EnumVariant {
            type_name, fields, ..
        }
        | ParsedPattern::Record {
            type_name, fields, ..
        } => {
            out.insert(type_name.to_cheap_string());
            for (_, _, field_pattern) in fields {
                collect_names_in_pattern(field_pattern, out);
            }
        }
        ParsedPattern::OptionSome { inner, .. } => {
            collect_names_in_pattern(inner, out);
        }
        ParsedPattern::Tuple { args, .. } => {
            for arg in args {
                collect_names_in_pattern(arg, out);
            }
        }
        ParsedPattern::Wildcard { .. }
        | ParsedPattern::Binding { .. }
        | ParsedPattern::BoolTrue { .. }
        | ParsedPattern::BoolFalse { .. }
        | ParsedPattern::IntLiteral { .. }
        | ParsedPattern::StringLiteral { .. }
        | ParsedPattern::OptionNone { .. } => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Document;
    use crate::DocumentAnnotator;
    use crate::DocumentId;
    use crate::hop::parsing::parse;
    use crate::hop::parsing::random_source;
    use crate::hop::typing::prelude::PRELUDE_SOURCE;
    use expect_test::{Expect, expect};
    use indoc::indoc;
    use rooted_paths::RootContainedFilePath;
    use txtar::Archive;

    fn run_check(archive_str: &str) -> (String, bool) {
        let archive = Archive::from(archive_str);
        let mut ast_output = Vec::new();
        let mut annotator = DocumentAnnotator::new()
            .with_severity_label()
            .with_lines_before(1)
            .with_location();

        let mut state = HashMap::new();
        let mut registry = TypeRegistry::default();
        let mut type_errors = HashMap::new();
        let mut type_annotations = HashMap::new();
        let mut definition_links = HashMap::new();
        let mut asset_references = HashMap::new();
        let mut typed_modules = HashMap::new();
        let mut document_ids = Vec::new();

        let prelude = DocumentId::Prelude;
        let mut prelude_parse_errors = Vec::new();
        let prelude_module = parse(
            Document::new(prelude.clone(), PRELUDE_SOURCE.to_string()),
            &mut prelude_parse_errors,
        );
        assert!(prelude_parse_errors.is_empty(), "{prelude_parse_errors:?}");
        typecheck(
            &[(&prelude, &prelude_module)],
            &mut state,
            &mut registry,
            &mut typed_modules,
            &mut type_errors,
            &mut type_annotations,
            &mut definition_links,
            &mut asset_references,
        );
        assert!(
            type_errors[&prelude].is_empty(),
            "{:?}",
            type_errors[&prelude]
        );

        for file in archive.iter() {
            if !file.name.ends_with(".hop") {
                panic!("Got invalid file name")
            }
            let source_code = file.content.trim();
            let mut parse_errors = Vec::new();
            let document_id = DocumentId::Project(RootContainedFilePath::new(&file.name).unwrap());
            document_ids.push(document_id.clone());
            let document = Document::new(document_id.clone(), source_code.to_string());
            let module = parse(document, &mut parse_errors);

            if !parse_errors.is_empty() {
                panic!(
                    "unexpected parse errors in type checker test for {}: {:?}",
                    document_id.as_str(),
                    parse_errors
                );
            }

            typecheck(
                &[(&document_id, &module)],
                &mut state,
                &mut registry,
                &mut typed_modules,
                &mut type_errors,
                &mut type_annotations,
                &mut definition_links,
                &mut asset_references,
            );

            if let Some(module_errors) = type_errors.get(&document_id) {
                annotator.annotate(module_errors.iter().map(|e| e.to_diagnostic()));
            }
        }

        let has_diagnostics = !annotator.is_empty();
        let actual = if has_diagnostics {
            annotator.render()
        } else {
            for document_id in &document_ids {
                if let Some(typed_module) = typed_modules.get(document_id) {
                    ast_output.push(format!("-- {} --\n{}", document_id.as_str(), typed_module));
                }
            }
            let types = registry.to_string();
            if !types.is_empty() {
                ast_output.push(format!("-- type registry --\n{}", types));
            }
            ast_output.join("\n")
        };
        (actual, has_diagnostics)
    }

    fn accept(archive_str: &str, expected: Expect) {
        let (actual, has_diagnostics) = run_check(archive_str);
        if has_diagnostics {
            panic!("expected no diagnostics, got:\n{actual}");
        }
        expected.assert_eq(&actual);
    }

    fn reject(archive_str: &str, expected: Expect) {
        let (actual, has_diagnostics) = run_check(archive_str);
        if !has_diagnostics {
            panic!("expected diagnostics but got none");
        }
        expected.assert_eq(&actual);
    }

    #[test]
    fn accepts_record_field_with_tuple_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                pub record Row {
                  cell: Tuple[Int, Array[String]],
                  only: Tuple[Int],
                  nothing: Tuple[],
                }
            "#},
            expect![[r#"
                -- main.hop --

                -- type registry --
                record Row {
                  cell: Tuple[Int, Array[String]],
                  only: Tuple[Int],
                  nothing: Tuple[],
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_escape_sequence_in_string_literal() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {
                  <div>{"bad\qescape"}</div>
                }
            "#},
            expect![[r#"
                error: Invalid escape sequence '\q'
                  --> main.hop (line 2, col 13)
                1 | fn Foo() -> Html {
                2 |   <div>{"bad\qescape"}</div>
                  |             ^^
            "#]],
        );
    }

    #[test]
    fn rejects_invalid_character_references_in_text() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {
                  <div>&foo; &amp &#0;</div>
                }
            "#},
            expect![[r#"
                error: Invalid character reference '&foo;'
                  --> main.hop (line 2, col 8)
                1 | fn Foo() -> Html {
                2 |   <div>&foo; &amp &#0;</div>
                  |        ^^^^^

                error: Invalid character reference '&amp'
                  --> main.hop (line 2, col 14)
                1 | fn Foo() -> Html {
                2 |   <div>&foo; &amp &#0;</div>
                  |              ^^^^

                error: Invalid character reference '&#0;'
                  --> main.hop (line 2, col 19)
                1 | fn Foo() -> Html {
                2 |   <div>&foo; &amp &#0;</div>
                  |                   ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_character_references_in_text() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {
                  <div>&amp; &copy; &#x1F600;</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      text("& © 😀"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_known_escape_sequences_in_string_literal() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {
                  <div>{"tab\there and \"quotes\" and back\\slash"}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape("tab\there and \"quotes\" and back\\slash"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_escape_sequence_in_quoted_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Label(text: String) -> Html {
                  <span>{text}</span>
                }

                fn Foo() -> Html {
                  <>
                    <input pattern="\d+"/>
                    <Label text="bad\qescape"/>
                  </>
                }
            "#},
            expect![[r#"
                error: Invalid escape sequence '\d'
                  --> main.hop (line 7, col 21)
                 6 |   <>
                 7 |     <input pattern="\d+"/>
                   |                     ^^

                error: Invalid escape sequence '\q'
                  --> main.hop (line 8, col 21)
                 7 |     <input pattern="\d+"/>
                 8 |     <Label text="bad\qescape"/>
                   |                     ^^
            "#]],
        );
    }

    #[test]
    fn accepts_known_escape_sequences_in_quoted_attribute() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {
                  <div title="tab\there and \"quotes\" and back\\slash"></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      title: escape("tab\there and \"quotes\" and back\\slash"),
                    ],
                    children: concat(),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_function_with_duplicate_parameter_names() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(x: Int, x: Int) -> Html {
                  <>
                    {x.to_string()}
                  </>
                }
            "#},
            expect![[r#"
                error: Duplicate parameter 'x'
                  --> main.hop (line 1, col 16)
                1 | fn Foo(x: Int, x: Int) -> Html {
                  |                ^
            "#]],
        );
    }

    #[test]
    fn rejects_function_with_duplicate_parameter_names_with_different_types() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(x: Int, x: String) -> Html {
                  <>
                    {x.to_string()}
                  </>
                }
            "#},
            expect![[r#"
                error: Duplicate parameter 'x'
                  --> main.hop (line 1, col 16)
                1 | fn Foo(x: Int, x: String) -> Html {
                  |                ^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_duplicate_parameter_names() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main(x: Int, x: Int) {
                  fn body() -> Html {
                    <>
                      {x.to_string()}
                    </>
                  }
                }
            "#},
            expect![[r#"
                error: Duplicate parameter 'x'
                  --> main.hop (line 1, col 19)
                1 | page Main(x: Int, x: Int) {
                  |                   ^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_duplicate_parameter_names_with_different_types() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main(x: Int, x: String) {
                  fn body() -> Html {
                    <>
                      {x.to_string()}
                    </>
                  }
                }
            "#},
            expect![[r#"
                error: Duplicate parameter 'x'
                  --> main.hop (line 1, col 19)
                1 | page Main(x: Int, x: String) {
                  |                   ^
            "#]],
        );
    }

    #[test]
    fn rejects_page_parameter_of_type_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main(content: Html) {
                  fn body() -> Html {
                    content
                  }
                }
            "#},
            expect![[r#"
                error: Html is not allowed in page parameters
                  --> main.hop (line 1, col 20)
                1 | page Main(content: Html) {
                  |                    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_inside_arrays_options_and_tuples() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(
                  items: Array[Html],
                  footer: Option[Html],
                  pair: Tuple[String, Html],
                ) -> Html {
                  <></>
                }
            "#},
            expect![[r#"
                error: Html is not allowed inside another type
                  --> main.hop (line 2, col 16)
                1 | fn Main(
                2 |   items: Array[Html],
                  |                ^^^^

                error: Html is not allowed inside another type
                  --> main.hop (line 3, col 18)
                2 |   items: Array[Html],
                3 |   footer: Option[Html],
                  |                  ^^^^

                error: Html is not allowed inside another type
                  --> main.hop (line 4, col 23)
                3 |   footer: Option[Html],
                4 |   pair: Tuple[String, Html],
                  |                       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_in_record_and_enum_fields() {
        reject(
            indoc! {r#"
                -- main.hop --
                record User {
                  name: String,
                  bio: Html,
                }

                enum Notice {
                  Empty,
                  Rich {content: Html},
                }
            "#},
            expect![[r#"
                error: Html is not allowed inside another type
                  --> main.hop (line 3, col 8)
                2 |   name: String,
                3 |   bio: Html,
                  |        ^^^^

                error: Html is not allowed inside another type
                  --> main.hop (line 8, col 18)
                7 |   Empty,
                8 |   Rich {content: Html},
                  |                  ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_built_into_an_option_an_array_or_a_tuple() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Badge() -> Html {
                  let badge = Some(<b>new</b>);
                  <></>
                }
                fn Rows() -> Html {
                  let rows = [<li>a</li>, <li>b</li>];
                  <></>
                }
                fn Pair() -> Html {
                  let pair = (1, <i>c</i>);
                  <></>
                }
            "#},
            expect![[r#"
                error: Html is not allowed inside another type
                  --> main.hop (line 2, col 20)
                 1 | fn Badge() -> Html {
                 2 |   let badge = Some(<b>new</b>);
                   |                    ^^^^^^^^^^

                error: Html is not allowed inside another type
                  --> main.hop (line 6, col 15)
                 5 | fn Rows() -> Html {
                 6 |   let rows = [<li>a</li>, <li>b</li>];
                   |               ^^^^^^^^^^

                error: Html is not allowed inside another type
                  --> main.hop (line 10, col 18)
                 9 | fn Pair() -> Html {
                10 |   let pair = (1, <i>c</i>);
                   |                  ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_empty_file() {
        accept(
            "-- main.hop --",
            expect![[r#"
                -- main.hop --
            "#]],
        );
    }

    #[test]
    fn rejects_function_used_as_param_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn B() -> Html {
                  <div></div>
                }
                fn Inner(child: B) -> Html {
                  <div></div>
                }
            "#},
            expect![[r#"
                error: 'B' is a function and cannot be used as a type
                  --> main.hop (line 4, col 17)
                3 | }
                4 | fn Inner(child: B) -> Html {
                  |                 ^
            "#]],
        );
    }

    #[test]
    fn rejects_function_used_as_field_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn B() -> Html {
                  <div></div>
                }
                record R {
                  field: B,
                }
            "#},
            expect![[r#"
                error: 'B' is a function and cannot be used as a type
                  --> main.hop (line 5, col 10)
                4 | record R {
                5 |   field: B,
                  |          ^
            "#]],
        );
    }

    #[test]
    fn accepts_let_in_function_body() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(first: String, last: String) -> Html {
                  let name = first.concat(" ").concat(last);
                  let greeting: String = "Hello ".concat(name);
                  <h1>{greeting}</h1>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(first: String, last: String) -> Html {
                  let name = string_concat(string_concat(first, " "), last) in let greeting = string_concat("Hello ", name) in element(
                    tag: "h1",
                    attrs: [],
                    children: concat(
                      escape(greeting),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_let_in_match_arm_and_block_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(title: Option[String]) -> String {
                  let prefix: Option[String] = { let p = "foo"; Some(p) };
                  match title {
                    Some(t) => {
                      let suffix = t.concat(" ");
                      suffix
                    },
                    None => match prefix { Some(p) => p, None => "" },
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(title: Option[String]) -> String {
                  let prefix = let p = "foo" in Some(p) in match title {
                    Some(t) => let suffix = string_concat(t, " ") in suffix,
                    None => match prefix {
                      Some(p) => p,
                      None => "",
                    },
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_let_with_mismatched_type_annotation() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Int {
                  let a: Int = "one";
                  a
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 2, col 16)
                1 | fn Main() -> Int {
                2 |   let a: Int = "one";
                  |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_function_body_with_lets_whose_tail_has_the_wrong_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn main() -> String {
                  let x = 20;
                  let y = 30;
                  x + y
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 4, col 3)
                3 |   let y = 30;
                4 |   x + y
                  |   ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_in_a_block_whose_tail_is_not_html_after_a_failed_let() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn missing_value() -> Int {
                  let (a, set_a) = create_state(0);
                  let b: Int = missing;
                  a + b
                }
                fn clash() -> Int {
                  let (c, set_c) = create_state(0);
                  let c = 1;
                  c
                }
            "#},
            expect![[r#"
                warning: Unused variable set_a
                  --> main.hop (line 2, col 11)
                 1 | fn missing_value() -> Int {
                 2 |   let (a, set_a) = create_state(0);
                   |           ^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 2, col 20)
                 1 | fn missing_value() -> Int {
                 2 |   let (a, set_a) = create_state(0);
                   |                    ^^^^^^^^^^^^^^^

                error: Undefined variable: missing
                  --> main.hop (line 3, col 16)
                 2 |   let (a, set_a) = create_state(0);
                 3 |   let b: Int = missing;
                   |                ^^^^^^^

                warning: Unused variable set_c
                  --> main.hop (line 7, col 11)
                 6 | fn clash() -> Int {
                 7 |   let (c, set_c) = create_state(0);
                   |           ^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 7, col 20)
                 6 | fn clash() -> Int {
                 7 |   let (c, set_c) = create_state(0);
                   |                    ^^^^^^^^^^^^^^^

                error: Variable c is already defined
                  --> main.hop (line 8, col 7)
                 7 |   let (c, set_c) = create_state(0);
                 8 |   let c = 1;
                   |       ^
            "#]],
        );
    }

    #[test]
    fn rejects_let_statement_shadowing_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(name: String) -> String {
                  let name = name.concat("!");
                  name
                }
            "#},
            expect![[r#"
                error: Variable name is already defined
                  --> main.hop (line 2, col 7)
                1 | fn Main(name: String) -> String {
                2 |   let name = name.concat("!");
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_let_shadowing_earlier_let() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Int {
                  let a = 1;
                  let a = 2;
                  a
                }
            "#},
            expect![[r#"
                error: Variable a is already defined
                  --> main.hop (line 3, col 7)
                2 |   let a = 1;
                3 |   let a = 2;
                  |       ^
            "#]],
        );
    }

    #[test]
    fn rejects_let_shadowing_loop_and_let_variables() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[Int]) -> Html {
                  let x = 1;
                  for item in items {
                    <div class={ let item = x; item }>{ let x = item; x }</div>
                  }
                }
            "#},
            expect![[r#"
                error: Variable item is already defined
                  --> main.hop (line 4, col 22)
                3 |   for item in items {
                4 |     <div class={ let item = x; item }>{ let x = item; x }</div>
                  |                      ^^^^

                error: Variable x is already defined
                  --> main.hop (line 4, col 45)
                3 |   for item in items {
                4 |     <div class={ let item = x; item }>{ let x = item; x }</div>
                  |                                             ^
            "#]],
        );
    }

    #[test]
    fn rejects_parameters_named_after_a_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label(text: String) -> String {
                  text
                }
                fn Main(label: String) -> Html {
                  <></>
                }
                page Home(label: String) {
                  fn body() -> Html {
                    <></>
                  }
                }
            "#},
            expect![[r#"
                error: Variable label is already defined
                  --> main.hop (line 4, col 9)
                 3 | }
                 4 | fn Main(label: String) -> Html {
                   |         ^^^^^

                error: Variable label is already defined
                  --> main.hop (line 7, col 11)
                 6 | }
                 7 | page Home(label: String) {
                   |           ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_bindings_named_after_an_imported_function() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub fn shout(text: String) -> String {
                  text
                }
                -- main.hop --
                import other::shout
                fn Main(items: Array[String], name: Option[String]) -> Html {
                  let greeting = shout("hi");
                  for shout in items {
                    match name {
                      Some(shout) => <>{greeting}</>,
                      None => <></>,
                    }
                  }
                }
            "#},
            expect![[r#"
                error: Variable shout is already defined
                  --> main.hop (line 4, col 7)
                 3 |   let greeting = shout("hi");
                 4 |   for shout in items {
                   |       ^^^^^

                error: Variable shout is already defined
                  --> main.hop (line 6, col 12)
                 5 |     match name {
                 6 |       Some(shout) => <>{greeting}</>,
                   |            ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_let_named_after_a_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn shout(text: String) -> String {
                  text
                }
                fn Main() -> String {
                  let shout = "hi";
                  "done"
                }
            "#},
            expect![[r#"
                error: Variable shout is already defined
                  --> main.hop (line 5, col 7)
                4 | fn Main() -> String {
                5 |   let shout = "hi";
                  |       ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_function_used_as_a_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label() -> String {
                  "label"
                }
                fn Main() -> String {
                  label
                }
            "#},
            expect![[r#"
                error: Function label cannot be used as a value
                  --> main.hop (line 5, col 3)
                4 | fn Main() -> String {
                5 |   label
                  |   ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_a_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(label: String) -> String {
                  label()
                }
            "#},
            expect![[r#"
                error: Variable label is not a function
                  --> main.hop (line 2, col 3)
                1 | fn Main(label: String) -> String {
                2 |   label()
                  |   ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unused_let() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Int {
                  let a = 1;
                  2
                }
            "#},
            expect![[r#"
                warning: Unused variable a
                  --> main.hop (line 2, col 7)
                1 | fn Main() -> Int {
                2 |   let a = 1;
                  |       ^
            "#]],
        );
    }

    #[test]
    fn rejects_let_used_outside_its_block() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(flag: Bool) -> Int {
                  match flag {
                    true => { let a = 1; a },
                    false => a,
                  }
                }
            "#},
            expect![[r#"
                error: Undefined variable: a
                  --> main.hop (line 4, col 14)
                3 |     true => { let a = 1; a },
                4 |     false => a,
                  |              ^
            "#]],
        );
    }

    #[test]
    fn accepts_children_in_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>
                        {children}
                    </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_fragment() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card() -> Html {
                    <div>
                        <><b>x</b><i>y</i></>
                    </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      concat(
                        element(
                          tag: "b",
                          attrs: [],
                          children: concat(
                            text("x"),
                          ),
                        ),
                        element(
                          tag: "i",
                          attrs: [],
                          children: concat(
                            text("y"),
                          ),
                        ),
                      ),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_children_named_param_receives_body_content() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>{children}</div>
                }

                fn Main() -> Html {
                    <Card>hello</Card>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  Card(children: concat(
                    text("hello"),
                  ))
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_call_of_function_returning_string() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Label(name: String) -> String {
                  name.concat("!")
                }

                fn Main() -> Html {
                  <p><Label name="a < b"/></p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Label(name: String) -> String {
                  string_concat(name, "!")
                }

                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(Label(name: "a < b")),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_call_of_uppercase_function_with_named_arguments() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Label(name: String) -> String {
                  name.concat("!")
                }

                fn Main() -> Html {
                  <p>{Label(name: "a < b")}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Label(name: String) -> String {
                  string_concat(name, "!")
                }

                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(Label(name: "a < b")),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_call_of_uppercase_function_with_positional_arguments() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Count(a: Int, b: Int) -> Int {
                  a + b
                }

                fn Main() -> Html {
                  <p>{Count(1, 2).to_string()}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Count(a: Int, b: Int) -> Int {
                  add(a, b)
                }

                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(Count(a: 1, b: 2).to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_call_of_uppercase_function_returning_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  <div>{children}</div>
                }

                fn Main() -> Html {
                  Card(children: <p>hi</p>)
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  Card(children: element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      text("hi"),
                    ),
                  ))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_call_of_undefined_uppercase_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record User {name: String}

                fn Main() -> Html {
                  <p>{User(name: "x")}</p>
                }
            "#},
            expect![[r#"
                error: Function User is not defined
                  --> main.hop (line 4, col 7)
                3 | fn Main() -> Html {
                4 |   <p>{User(name: "x")}</p>
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_call_of_uppercase_function_with_wrong_argument_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Label(name: String) -> String {
                  name
                }

                fn Main() -> Html {
                  <p>{Label(name: 1)}</p>
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 6, col 19)
                5 | fn Main() -> Html {
                6 |   <p>{Label(name: 1)}</p>
                  |                   ^
            "#]],
        );
    }

    #[test]
    fn rejects_markup_call_of_function_returning_int() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Count() -> Int {
                  1
                }

                fn Main() -> Html {
                  <p><Count/></p>
                }
            "#},
            expect![[r#"
                error: Expected String or Html got Int
                  --> main.hop (line 6, col 7)
                5 | fn Main() -> Html {
                6 |   <p><Count/></p>
                  |       ^^^^^
            "#]],
        );
    }

    // A markup call is shorthand for a call expression in an interpolation.
    // Each pair below typechecks to the same expression.
    #[test]
    fn accepts_markup_call_as_shorthand_for_call_expression() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Badge(
                  label: String,
                  children: Html,
                ) -> Html {
                  <span>
                    {label}
                    {children}
                  </span>
                }

                fn Dot() -> Html {
                  <i></i>
                }

                fn Flag(on: Bool) -> String {
                  match on {
                    true => "on",
                    false => "off",
                  }
                }

                fn Main(name: String) -> Html {
                  <div>
                    <Badge label="new"><b>!</b></Badge>
                    {Badge(label: "new", children: <><b>!</b></>)}
                    <Badge label={name}></Badge>
                    {Badge(label: name, children: <></>)}
                    <Dot/>
                    {Dot()}
                    <Flag on={true}/>
                    {Flag(on: true)}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Badge(label: String, children: Html) -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: concat(
                      escape(label),
                      children,
                    ),
                  )
                }

                fn Dot() -> Html {
                  element(
                    tag: "i",
                    attrs: [],
                    children: concat(),
                  )
                }

                fn Flag(on: Bool) -> String {
                  match on {
                    true => "on",
                    false => "off",
                  }
                }

                fn Main(name: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Badge(label: "new", children: concat(
                        element(
                          tag: "b",
                          attrs: [],
                          children: concat(
                            text("!"),
                          ),
                        ),
                      )),
                      Badge(label: "new", children: concat(
                        element(
                          tag: "b",
                          attrs: [],
                          children: concat(
                            text("!"),
                          ),
                        ),
                      )),
                      Badge(label: name, children: concat()),
                      Badge(label: name, children: concat()),
                      Dot(),
                      Dot(),
                      escape(Flag(on: true)),
                      escape(Flag(on: true)),
                    ),
                  )
                }
            "#]],
        );
    }

    // Each pair below fails with the same message.
    #[test]
    fn rejects_markup_call_and_call_expression_alike() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Badge(
                  label: String,
                  children: Html,
                ) -> Html {
                  <span>
                    {label}
                    {children}
                  </span>
                }

                fn Dot() -> Html {
                  <i></i>
                }

                fn Count() -> Int {
                  1
                }

                fn Main() -> Html {
                  <div>
                    <Badge label="new"/>
                    {Badge(label: "new")}
                    <Badge/>
                    {Badge()}
                    <Dot></Dot>
                    {Dot(children: <></>)}
                    <Badge label={1}><b>!</b></Badge>
                    {Badge(label: 1, children: <><b>!</b></>)}
                    <Badge label="new" size="s"><b>!</b></Badge>
                    {Badge(label: "new", size: "s", children: <><b>!</b></>)}
                    <Count/>
                    {Count()}
                  </div>
                }
            "#},
            expect![[r#"
                error: Function Badge requires arguments: children
                  --> main.hop (line 21, col 6)
                20 |   <div>
                21 |     <Badge label="new"/>
                   |      ^^^^^

                error: Function Badge requires arguments: children
                  --> main.hop (line 22, col 6)
                21 |     <Badge label="new"/>
                22 |     {Badge(label: "new")}
                   |      ^^^^^^^^^^^^^^^^^^^

                error: Function Badge requires arguments: label, children
                  --> main.hop (line 23, col 6)
                22 |     {Badge(label: "new")}
                23 |     <Badge/>
                   |      ^^^^^

                error: Function Badge requires arguments: label, children
                  --> main.hop (line 24, col 6)
                23 |     <Badge/>
                24 |     {Badge()}
                   |      ^^^^^^^

                error: Function Dot does not accept argument 'children'
                  --> main.hop (line 25, col 12)
                24 |     {Badge()}
                25 |     <Dot></Dot>
                   |            ^^^

                error: Function Dot does not accept argument 'children'
                  --> main.hop (line 26, col 10)
                25 |     <Dot></Dot>
                26 |     {Dot(children: <></>)}
                   |          ^^^^^^^^

                error: Expected String got Int
                  --> main.hop (line 27, col 19)
                26 |     {Dot(children: <></>)}
                27 |     <Badge label={1}><b>!</b></Badge>
                   |                   ^

                error: Expected String got Int
                  --> main.hop (line 28, col 19)
                27 |     <Badge label={1}><b>!</b></Badge>
                28 |     {Badge(label: 1, children: <><b>!</b></>)}
                   |                   ^

                error: Function Badge does not accept argument 'size'
                  --> main.hop (line 29, col 24)
                28 |     {Badge(label: 1, children: <><b>!</b></>)}
                29 |     <Badge label="new" size="s"><b>!</b></Badge>
                   |                        ^^^^

                error: Function Badge does not accept argument 'size'
                  --> main.hop (line 30, col 26)
                29 |     <Badge label="new" size="s"><b>!</b></Badge>
                30 |     {Badge(label: "new", size: "s", children: <><b>!</b></>)}
                   |                          ^^^^

                error: Expected String or Html got Int
                  --> main.hop (line 31, col 6)
                30 |     {Badge(label: "new", size: "s", children: <><b>!</b></>)}
                31 |     <Count/>
                   |      ^^^^^

                error: Expected String or Html got Int
                  --> main.hop (line 32, col 6)
                31 |     <Count/>
                32 |     {Count()}
                   |      ^^^^^^^
            "#]],
        );
    }

    // The attribute shorthands and an optional `children` desugar the same
    // way. Each pair below typechecks to the same expression.
    #[test]
    fn accepts_attribute_shorthands_as_call_expression_arguments() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Badge(
                  label: String,
                  children: Html,
                ) -> Html {
                  <span>
                    {label}
                    {children}
                  </span>
                }

                fn Card(children?: Html = <></>) -> Html {
                  <div>
                    {children}
                  </div>
                }

                fn Main() -> Html {
                  <div>
                    <Badge label="say \"hi\" \\o/"></Badge>
                    {Badge(label: "say \"hi\" \\o/", children: <></>)}
                    <Badge label="new" children={<><b>!</b></>}/>
                    {Badge(label: "new", children: <><b>!</b></>)}
                    <Card/>
                    {Card()}
                    <Card></Card>
                    {Card(children: <></>)}
                    <Card><i>x</i></Card>
                    {Card(children: <><i>x</i></>)}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Badge(label: String, children: Html) -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: concat(
                      escape(label),
                      children,
                    ),
                  )
                }

                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Badge(label: "say \"hi\" \\o/", children: concat()),
                      Badge(label: "say \"hi\" \\o/", children: concat()),
                      Badge(label: "new", children: concat(
                        element(
                          tag: "b",
                          attrs: [],
                          children: concat(
                            text("!"),
                          ),
                        ),
                      )),
                      Badge(label: "new", children: concat(
                        element(
                          tag: "b",
                          attrs: [],
                          children: concat(
                            text("!"),
                          ),
                        ),
                      )),
                      Card(children: concat()),
                      Card(children: concat()),
                      Card(children: concat()),
                      Card(children: concat()),
                      Card(children: concat(
                        element(
                          tag: "i",
                          attrs: [],
                          children: concat(
                            text("x"),
                          ),
                        ),
                      )),
                      Card(children: concat(
                        element(
                          tag: "i",
                          attrs: [],
                          children: concat(
                            text("x"),
                          ),
                        ),
                      )),
                    ),
                  )
                }
            "#]],
        );
    }

    // Each pair below fails with the same message.
    #[test]
    fn rejects_attribute_shorthands_and_call_expression_arguments_alike() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Badge(
                  label: String,
                  children: Html,
                ) -> Html {
                  <span>
                    {label}
                    {children}
                  </span>
                }

                fn Text(children: String) -> Html {
                  <p>{children}</p>
                }

                fn Main() -> Html {
                  <div>
                    <Badge label={true}><b>!</b></Badge>
                    {Badge(label: true, children: <><b>!</b></>)}
                    <Text>x</Text>
                    {Text(children: <>x</>)}
                    <Badge label="new" children={<></>}></Badge>
                    {Badge(label: "new", children: <></>, children: <></>)}
                    <Nope/>
                    {Nope()}
                  </div>
                }
            "#},
            expect![[r#"
                error: Expected String got Bool
                  --> main.hop (line 17, col 19)
                16 |   <div>
                17 |     <Badge label={true}><b>!</b></Badge>
                   |                   ^^^^

                error: Expected String got Bool
                  --> main.hop (line 18, col 19)
                17 |     <Badge label={true}><b>!</b></Badge>
                18 |     {Badge(label: true, children: <><b>!</b></>)}
                   |                   ^^^^

                error: Expected String got Html
                  --> main.hop (line 19, col 11)
                18 |     {Badge(label: true, children: <><b>!</b></>)}
                19 |     <Text>x</Text>
                   |           ^

                error: Expected String got Html
                  --> main.hop (line 20, col 21)
                19 |     <Text>x</Text>
                20 |     {Text(children: <>x</>)}
                   |                     ^^^^^^

                error: Argument 'children' is supplied more than once
                  --> main.hop (line 21, col 43)
                20 |     {Text(children: <>x</>)}
                21 |     <Badge label="new" children={<></>}></Badge>
                   |                                           ^^^^^

                error: Argument 'children' is supplied more than once
                  --> main.hop (line 22, col 43)
                21 |     <Badge label="new" children={<></>}></Badge>
                22 |     {Badge(label: "new", children: <></>, children: <></>)}
                   |                                           ^^^^^^^^

                error: Function Nope is not defined
                  --> main.hop (line 23, col 6)
                22 |     {Badge(label: "new", children: <></>, children: <></>)}
                23 |     <Nope/>
                   |      ^^^^

                error: Function Nope is not defined
                  --> main.hop (line 24, col 6)
                23 |     <Nope/>
                24 |     {Nope()}
                   |      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_attribute_without_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Toggle(on: Bool) -> String {
                  match on {
                    true => "on",
                    false => "off",
                  }
                }

                fn Label(text: String) -> String {
                  text
                }

                fn Count(n: Int) -> String {
                  n.to_string()
                }

                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest></button>
                }

                fn Main() -> Html {
                  <div>
                    <input required/>
                    <div hidden></div>
                    <Toggle on/>
                    <Label text/>
                    <Count n/>
                    <Button disabled/>
                    <Button title/>
                    <Label Text/>
                  </div>
                }
            "#},
            expect![[r#"
                error: Attribute 'required' needs a value, such as required={true}
                  --> main.hop (line 22, col 12)
                21 |   <div>
                22 |     <input required/>
                   |            ^^^^^^^^

                error: Attribute 'hidden' needs a value, such as hidden=""
                  --> main.hop (line 23, col 10)
                22 |     <input required/>
                23 |     <div hidden></div>
                   |          ^^^^^^

                error: Attribute 'on' needs a value, such as on={true}
                  --> main.hop (line 24, col 13)
                23 |     <div hidden></div>
                24 |     <Toggle on/>
                   |             ^^

                error: Attribute 'text' needs a value, such as text=""
                  --> main.hop (line 25, col 12)
                24 |     <Toggle on/>
                25 |     <Label text/>
                   |            ^^^^

                error: Attribute 'n' needs a value
                  --> main.hop (line 26, col 12)
                25 |     <Label text/>
                26 |     <Count n/>
                   |            ^

                error: Attribute 'disabled' needs a value, such as disabled={true}
                  --> main.hop (line 27, col 13)
                26 |     <Count n/>
                27 |     <Button disabled/>
                   |             ^^^^^^^^

                error: Attribute 'title' needs a value, such as title=""
                  --> main.hop (line 28, col 13)
                27 |     <Button disabled/>
                28 |     <Button title/>
                   |             ^^^^^

                error: Attribute 'Text' needs a value, such as Text=""
                  --> main.hop (line 29, col 12)
                28 |     <Button title/>
                29 |     <Label Text/>
                   |            ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_rest_attributes_as_call_expression_arguments() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Button(
                  kind: String,
                  ...rest: Omit[HtmlButtonParams, "class", "children"],
                ) -> Html {
                  <button class={kind} ...rest>
                    {kind}
                  </button>
                }

                fn Card(title: String) -> Html {
                  <div>{title}</div>
                }

                fn Wrapper(...rest: Params[Card]) -> Html {
                  <Card ...rest/>
                }

                fn Main(name: String) -> Html {
                  <div>
                    <Button kind="k" id="x" type={name}/>
                    {Button(kind: "k", id: "x", type: name)}
                    <Button kind="k" aria-label="Save" data-id={name}/>
                    {Button("kind": "k", "aria-label": "Save", "data-id": name)}
                    <Wrapper title="hi"/>
                    {Wrapper(title: "hi")}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Button(kind: String, ...rest) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      class: escape(kind),
                      ...rest,
                    ],
                    children: concat(
                      escape(kind),
                    ),
                  )
                }

                fn Card(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Main(name: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Button(kind: "k", rest: [
                        id: escape("x"),
                        type: escape(name),
                      ]),
                      Button(kind: "k", rest: [
                        id: escape("x"),
                        type: escape(name),
                      ]),
                      Button(kind: "k", rest: [
                        aria-label: escape("Save"),
                        data-id: escape(name),
                      ]),
                      Button(kind: "k", rest: [
                        aria-label: escape("Save"),
                        data-id: escape(name),
                      ]),
                      Wrapper(title: "hi", rest: []),
                      Wrapper(title: "hi", rest: []),
                    ),
                  )
                }

                fn Wrapper(title: String, ...rest) -> Html {
                  Card(title: title)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_attributes_and_call_expression_arguments_alike() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(
                  kind: String,
                  ...rest: Omit[HtmlButtonParams, "class", "children"],
                ) -> Html {
                  <button class={kind} ...rest>
                    {kind}
                  </button>
                }

                fn Main() -> Html {
                  <div>
                    <Button kind="k" href="/"/>
                    {Button(kind: "k", href: "/")}
                    <Button kind="k" class="c"/>
                    {Button(kind: "k", class: "c")}
                    <Button kind="k" id={1}/>
                    {Button(kind: "k", id: 1)}
                  </div>
                }
            "#},
            expect![[r#"
                error: Function Button does not accept argument 'href'
                  --> main.hop (line 12, col 22)
                11 |   <div>
                12 |     <Button kind="k" href="/"/>
                   |                      ^^^^

                error: Function Button does not accept argument 'href'
                  --> main.hop (line 13, col 24)
                12 |     <Button kind="k" href="/"/>
                13 |     {Button(kind: "k", href: "/")}
                   |                        ^^^^

                error: Function Button does not accept argument 'class'
                  --> main.hop (line 14, col 22)
                13 |     {Button(kind: "k", href: "/")}
                14 |     <Button kind="k" class="c"/>
                   |                      ^^^^^

                error: Function Button does not accept argument 'class'
                  --> main.hop (line 15, col 24)
                14 |     <Button kind="k" class="c"/>
                15 |     {Button(kind: "k", class: "c")}
                   |                        ^^^^^

                error: Expected String got Int
                  --> main.hop (line 16, col 26)
                15 |     {Button(kind: "k", class: "c")}
                16 |     <Button kind="k" id={1}/>
                   |                          ^

                error: Expected String got Int
                  --> main.hop (line 17, col 28)
                16 |     <Button kind="k" id={1}/>
                17 |     {Button(kind: "k", id: 1)}
                   |                            ^
            "#]],
        );
    }

    #[test]
    fn rejects_attribute_names_that_differ_only_in_case() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(
                  kind: String,
                  ...rest: Omit[HtmlButtonParams, "class", "children"],
                ) -> Html {
                  <button class={kind} ...rest>
                    {kind}
                  </button>
                }

                fn Main() -> Html {
                  <div>
                    {Button(kind: "k", id: "a", "ID": "b")}
                    <Button kind="k" Class="c"/>
                    {Button(kind: "k", "Class": "c")}
                  </div>
                }
            "#},
            expect![[r#"
                error: Argument 'ID' is supplied more than once
                  --> main.hop (line 12, col 33)
                11 |   <div>
                12 |     {Button(kind: "k", id: "a", "ID": "b")}
                   |                                 ^^^^

                error: Function Button does not accept argument 'Class'
                  --> main.hop (line 13, col 22)
                12 |     {Button(kind: "k", id: "a", "ID": "b")}
                13 |     <Button kind="k" Class="c"/>
                   |                      ^^^^^

                error: Function Button does not accept argument 'Class'
                  --> main.hop (line 14, col 24)
                13 |     <Button kind="k" Class="c"/>
                14 |     {Button(kind: "k", "Class": "c")}
                   |                        ^^^^^^^
            "#]],
        );
    }

    // A name that differs from a parameter only in case passes that parameter,
    // and does not go to the rest.
    #[test]
    fn accepts_argument_names_that_differ_only_in_case_from_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Badge(label: String) -> Html {
                  <span>
                    {label}
                  </span>
                }

                fn Card(
                  title?: String = "untitled",
                  ...rest: Omit[HtmlDivParams, "children", "title"],
                ) -> Html {
                  <div ...rest>
                    {title}
                  </div>
                }

                fn Main() -> Html {
                  <div>
                    <Badge Label="a"/>
                    {Badge("LABEL": "b")}
                    <Card Title="c"/>
                    {Card("TITLE": "d")}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Badge(label: String) -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: concat(
                      escape(label),
                    ),
                  )
                }

                fn Card(title: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Badge(label: "a"),
                      Badge(label: "b"),
                      Card(title: "c", rest: []),
                      Card(title: "d", rest: []),
                    ),
                  )
                }
            "#]],
        );
    }

    // A parameter written in another case at the site of a rest spread is
    // supplied there, so the rest does not carry it.
    #[test]
    fn accepts_parameter_written_in_another_case_where_the_rest_is_spread() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(
                  title: String,
                  ...rest: Omit[HtmlDivParams, "children", "title"],
                ) -> Html {
                  <div ...rest>
                    {title}
                  </div>
                }

                fn Wrapper(...rest: Omit[Params[Card], "Title"]) -> Html {
                  <Card Title="w" ...rest/>
                }

                fn Main() -> Html {
                  <Wrapper data-x="y"/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(title: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Main() -> Html {
                  Wrapper(rest: [
                    data-x: escape("y"),
                  ])
                }

                fn Wrapper(...rest) -> Html {
                  Card(title: "w", rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    // A rest spread into a call expression forwards the rest as the spread
    // into a markup call does. Primary and Secondary typecheck to the same
    // body, apart from the kind.
    #[test]
    fn accepts_rest_spread_as_call_expression_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Button(
                  kind: String,
                  ...rest: Omit[HtmlButtonParams, "class", "children"],
                ) -> Html {
                  <button class={kind} ...rest>
                    {kind}
                  </button>
                }

                fn Primary(...rest: Omit[Params[Button], "kind"]) -> Html {
                  <Button kind="primary" ...rest/>
                }

                fn Secondary(...rest: Omit[Params[Button], "kind"]) -> Html {
                  Button(kind: "secondary", ...rest)
                }

                fn Main() -> Html {
                  <div>
                    <Primary type="submit"/>
                    {Secondary(type: "submit")}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Button(kind: String, ...rest) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      class: escape(kind),
                      ...rest,
                    ],
                    children: concat(
                      escape(kind),
                    ),
                  )
                }

                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Primary(rest: [
                        type: escape("submit"),
                      ]),
                      Secondary(rest: [
                        type: escape("submit"),
                      ]),
                    ),
                  )
                }

                fn Primary(...rest) -> Html {
                  Button(kind: "primary", rest: [
                    ...rest,
                  ])
                }

                fn Secondary(...rest) -> Html {
                  Button(kind: "secondary", rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_required_arg_forwarded_through_rest_spread_in_call_expression() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                  <div>{title}</div>
                }

                fn Wrapper(...rest: Params[Card]) -> Html {
                  Card(...rest)
                }

                fn Main() -> Html {
                  <div>
                    <Wrapper title="hi"/>
                    {Wrapper(title: "hi")}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Wrapper(title: "hi", rest: []),
                      Wrapper(title: "hi", rest: []),
                    ),
                  )
                }

                fn Wrapper(title: String, ...rest) -> Html {
                  Card(title: title)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_spread_in_call_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                  <div>{title}</div>
                }

                fn Wrapper(...rest: Params[Card]) -> Html {
                  Card(...rest)
                }

                fn Twice(...rest: Params[Card]) -> Html {
                  <div>
                    {Card(...rest)}
                    <Card ...rest/>
                  </div>
                }

                fn Main() -> Html {
                  <div>
                    <Wrapper/>
                    {Wrapper()}
                  </div>
                }

                page Home() {
                  fn body() -> Html {
                    Card(...rest)
                  }
                }
            "#},
            expect![[r#"
                error: Rest parameter 'rest' is spread more than once
                  --> main.hop (line 12, col 11)
                11 |     {Card(...rest)}
                12 |     <Card ...rest/>
                   |           ^^^^^^^

                error: Function Wrapper requires arguments: title
                  --> main.hop (line 18, col 6)
                17 |   <div>
                18 |     <Wrapper/>
                   |      ^^^^^^^

                error: Function Wrapper requires arguments: title
                  --> main.hop (line 19, col 6)
                18 |     <Wrapper/>
                19 |     {Wrapper()}
                   |      ^^^^^^^^^

                error: Function Card requires arguments: title
                  --> main.hop (line 25, col 5)
                24 |   fn body() -> Html {
                25 |     Card(...rest)
                   |     ^^^^^^^^^^^^^

                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 25, col 10)
                24 |   fn body() -> Html {
                25 |     Card(...rest)
                   |          ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_positional_argument_for_a_parameter_the_rest_carries() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                  <div>{title}</div>
                }

                fn Wrapper(...rest: Params[Card]) -> Html {
                  <Card ...rest/>
                }

                fn Main() -> Html {
                  <div>
                    {Wrapper(title: "hi")}
                    {Wrapper("hi")}
                  </div>
                }
            "#},
            expect![[r#"
                error: Function Wrapper expects 0 argument(s), got 1
                  --> main.hop (line 12, col 6)
                11 |     {Wrapper(title: "hi")}
                12 |     {Wrapper("hi")}
                   |      ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_rest_spread_cycle_through_call_expressions() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn A(...rest: Params[B]) -> Html {
                  B(...rest)
                }

                fn B(...rest: Params[A]) -> Html {
                  <A ...rest/>
                }
            "#},
            expect![[r#"
                error: The row of the rest parameter of A depends on itself
                  --> main.hop (line 1, col 15)
                1 | fn A(...rest: Params[B]) -> Html {
                  |               ^^^^^^^^^

                error: The row of the rest parameter of B depends on itself
                  --> main.hop (line 5, col 15)
                4 | 
                5 | fn B(...rest: Params[A]) -> Html {
                  |               ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_markup_call_without_children() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>{children}</div>
                }

                fn Main() -> Html {
                    <Card />
                }
            "#},
            expect![[r#"
                error: Function Card requires arguments: children
                  --> main.hop (line 6, col 6)
                5 | fn Main() -> Html {
                6 |     <Card />
                  |      ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_both_tag_forms_for_optional_children() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children?: Html = <></>) -> Html {
                    <div>{children}</div>
                }

                fn Main() -> Html {
                    <>
                        <Card/>
                        <Card></Card>
                    </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  concat(
                    Card(children: concat()),
                    Card(children: concat()),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_empty_content_for_required_children() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>{children}</div>
                }

                fn Main() -> Html {
                    <Card></Card>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  Card(children: concat())
                }
            "#]],
        );
    }

    #[test]
    fn accepts_comment_only_content_for_required_children() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>{children}</div>
                }

                fn Main() -> Html {
                    <Card>
                        <!-- nothing yet -->
                    </Card>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  Card(children: concat())
                }
            "#]],
        );
    }

    #[test]
    fn accepts_explicit_children_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>{children}</div>
                }

                fn Main(children: Html) -> Html {
                    <Card children={children} />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main(children: Html) -> Html {
                  Card(children: children)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_children_in_page() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                      <div>
                          {children}
                      </div>
                  }
                }
            "#},
            expect![[r#"
                error: Undefined variable: children
                  --> main.hop (line 4, col 12)
                3 |       <div>
                4 |           {children}
                  |            ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_recursive_function_with_children() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Tree(children: Html) -> Html {
                	<div>
                		<Tree>{children}</Tree>
                	</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Tree(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Tree(children: concat(
                        children,
                      )),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_children_in_expression_position() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div class={children}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Html
                  --> main.hop (line 2, col 17)
                1 | fn Card(children: Html) -> Html {
                2 |     <div class={children}></div>
                  |                 ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unused_let_binding_bound_from_children() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    let content: Html = children;
                    <div></div>
                }
            "#},
            expect![[r#"
                error: Html value content is never used
                  --> main.hop (line 2, col 9)
                1 | fn Card(children: Html) -> Html {
                2 |     let content: Html = children;
                  |         ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_explicit_children_arg_combined_with_element_children() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                    <div>{children}</div>
                }

                fn Main(children: Html) -> Html {
                    <Card children={children}>children</Card>
                }
            "#},
            expect![[r#"
                error: Argument 'children' is supplied more than once
                  --> main.hop (line 6, col 31)
                5 | fn Main(children: Html) -> Html {
                6 |     <Card children={children}>children</Card>
                  |                               ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_without_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  concat()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_markup_call_of_undefined_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                	<h1>Hello,
                        <Bar>
                            <div></div>
                        </Bar>
                    </h1>
                }
            "#},
            expect![[r#"
                error: Function Bar is not defined
                  --> main.hop (line 3, col 10)
                2 |     <h1>Hello,
                3 |         <Bar>
                  |          ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_when_a_function_calls_itself() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                	<h1>Hello, <Main/>!</h1>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "h1",
                    attrs: [],
                    children: concat(
                      text("Hello, "),
                      Main(),
                      text("!"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_import_references_a_module_that_does_not_exist() {
        reject(
            indoc! {r#"
                -- main.hop --
                import other::Foo

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                error: Module other was not found
                  --> main.hop (line 1, col 8)
                1 | import other::Foo
                  |        ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_import_references_a_function_that_does_not_exist() {
        reject(
            indoc! {r#"
                -- other.hop --
                fn Bar() -> Html {<></>}
                -- main.hop --
                import other::Foo

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                error: Module other does not declare Foo
                  --> main.hop (line 1, col 15)
                1 | import other::Foo
                  |               ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_import_references_a_function_from_an_empty_module() {
        reject(
            indoc! {r#"
                -- other.hop --
                -- main.hop --
                import other::Foo

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                error: Module other does not declare Foo
                  --> main.hop (line 1, col 15)
                1 | import other::Foo
                  |               ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_import_of_non_pub_function() {
        reject(
            indoc! {r#"
                -- other.hop --
                fn Foo() -> Html {<></>}
                -- main.hop --
                import other::Foo

                fn Main() -> Html {
                  <Foo/>
                }
            "#},
            expect![[r#"
                error: Foo from module other is not public
                  --> main.hop (line 1, col 15)
                1 | import other::Foo
                  |               ^^^

                error: Function Foo is not defined
                  --> main.hop (line 4, col 4)
                3 | fn Main() -> Html {
                4 |   <Foo/>
                  |    ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_import_of_non_pub_record() {
        reject(
            indoc! {r#"
                -- other.hop --
                record Foo {
                  name: String,
                }
                -- main.hop --
                import other::Foo

                fn Main(foo: Foo) -> Html {
                  <div>{foo.name}</div>
                }
            "#},
            expect![[r#"
                error: Foo from module other is not public
                  --> main.hop (line 1, col 15)
                1 | import other::Foo
                  |               ^^^

                error: Type 'Foo' is not defined
                  --> main.hop (line 3, col 14)
                2 | 
                3 | fn Main(foo: Foo) -> Html {
                  |              ^^^

                error: Undefined variable: foo
                  --> main.hop (line 4, col 9)
                3 | fn Main(foo: Foo) -> Html {
                4 |   <div>{foo.name}</div>
                  |         ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_import_of_non_pub_enum() {
        reject(
            indoc! {r#"
                -- other.hop --
                enum Color {
                  Red,
                  Green,
                }
                -- main.hop --
                import other::Color

                fn Main(color: Color) -> Html {
                  <div>{match color {
                    Color::Red => "red",
                    Color::Green => "green",
                  }}</div>
                }
            "#},
            expect![[r#"
                error: Color from module other is not public
                  --> main.hop (line 1, col 15)
                1 | import other::Color
                  |               ^^^^^

                error: Type 'Color' is not defined
                  --> main.hop (line 3, col 16)
                2 | 
                3 | fn Main(color: Color) -> Html {
                  |                ^^^^^

                error: Undefined variable: color
                  --> main.hop (line 4, col 15)
                3 | fn Main(color: Color) -> Html {
                4 |   <div>{match color {
                  |               ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_import_of_pub_function() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub fn Foo() -> Html {
                  <span>hi</span>
                }
                -- main.hop --
                import other::Foo

                fn Main() -> Html {
                  <Foo/>
                }
            "#},
            expect![[r#"
                -- other.hop --
                fn Foo() -> Html {
                  element(
                    tag: "span",
                    attrs: [],
                    children: concat(
                      text("hi"),
                    ),
                  )
                }

                -- main.hop --
                fn Main() -> Html {
                  Foo()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_import_of_pub_record() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub record Foo {
                  name: String,
                }
                -- main.hop --
                import other::Foo

                fn Main(foo: Foo) -> Html {
                  <div>{foo.name}</div>
                }
            "#},
            expect![[r#"
                -- other.hop --

                -- main.hop --
                fn Main(foo: Foo) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(foo.name),
                    ),
                  )
                }

                -- type registry --
                record Foo {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_import_of_pub_enum() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub enum Color {
                  Red,
                  Green,
                }
                -- main.hop --
                import other::Color

                fn Main(color: Color) -> Html {
                  <div>{match color {
                    Color::Red => "red",
                    Color::Green => "green",
                  }}</div>
                }
            "#},
            expect![[r#"
                -- other.hop --

                -- main.hop --
                fn Main(color: Color) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(match color {
                        Color::Red => "red",
                        Color::Green => "green",
                      }),
                    ),
                  )
                }

                -- type registry --
                enum Color {
                  Red,
                  Green,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_is_imported_without_being_used() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub fn Foo() -> Html {<></>}

                -- main.hop --
                import other::Foo

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                warning: Unused import 'Foo'
                  --> main.hop (line 1, col 1)
                1 | import other::Foo
                  | ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_duplicate_function_and_checks_calls_against_the_first() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(a: Int) -> Html {
                  <>{a.to_string()}</>
                }
                fn Foo(b: String) -> Html {
                  <>{b}</>
                }
                fn Main() -> Html {
                  <Foo a={1}/>
                }
            "#},
            expect![[r#"
                error: Foo is already defined
                  --> main.hop (line 4, col 4)
                3 | }
                4 | fn Foo(b: String) -> Html {
                  |    ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_import_used_only_in_a_record_pattern() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub record User {name: String}
                pub record Account {user: User}
                -- main.hop --
                import other::Account
                import other::User
                fn Main(account: Account) -> Html {
                  match account.user {
                    User {name: n} => <>{n}</>,
                  }
                }
            "#},
            expect![[r#"
                -- other.hop --

                -- main.hop --
                fn Main(account: Account) -> Html {
                  match account.user {
                    User {name: n} => concat(
                      escape(n),
                    ),
                  }
                }

                -- type registry --
                record Account {
                  user: User,
                }

                record User {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_import_used_only_in_a_let_or_for_pattern() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub record Item {label: String}
                pub record Column {label: String}
                pub record Cell {label: String}
                pub record Row {label: String}
                pub fn item() -> Item {
                  Item {label: "A"}
                }
                pub fn columns() -> Array[Column] {
                  [Column {label: "B"}]
                }
                pub fn cell() -> Cell {
                  Cell {label: "C"}
                }
                pub fn row() -> Row {
                  Row {label: "D"}
                }
                -- main.hop --
                import other::Cell
                import other::Column
                import other::Item
                import other::Row
                import other::cell
                import other::columns
                import other::item
                import other::row
                fn Main() -> Html {
                  let Item {label: a} = item();
                  let d = {
                    let Row {label: d} = row();
                    d
                  };
                  <>
                    {a}
                    {d}
                    {for Column {label: b} in columns() {
                      let Cell {label: c} = cell();
                      <>{b}{c}</>
                    }}
                  </>
                }
            "#},
            expect![[r#"
                -- other.hop --
                fn cell() -> Cell {
                  Cell {label: "C"}
                }

                fn columns() -> Array[Column] {
                  [Column {label: "B"}]
                }

                fn item() -> Item {
                  Item {label: "A"}
                }

                fn row() -> Row {
                  Row {label: "D"}
                }

                -- main.hop --
                fn Main() -> Html {
                  let Item {label: a} = item() in let d = let Row {label: d} = row() in d in concat(
                    escape(a),
                    escape(d),
                    for Column {label: b} in columns() {
                      let Cell {label: c} = cell() in concat(
                        escape(b),
                        escape(c),
                      )
                    },
                  )
                }

                -- type registry --
                record Cell {
                  label: String,
                }

                record Column {
                  label: String,
                }

                record Item {
                  label: String,
                }

                record Row {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_tuple_pattern() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(pair: Tuple[Bool, String]) -> Html {
                  match pair {
                    (true, name) => <>{name}</>,
                    (false, _) => <>none</>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(pair: Tuple[Bool, String]) -> Html {
                  match pair {
                    (true, name) => concat(
                      escape(name),
                    ),
                    (false, _) => concat(
                      text("none"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_on_tuple_expression() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(admin: Bool, name: Option[String]) -> Html {
                  match (admin, name) {
                    (true, Some(n)) => <>admin {n}</>,
                    (true, None) => <>admin</>,
                    (false, _) => <>guest</>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(admin: Bool, name: Option[String]) -> Html {
                  match (admin, name) {
                    (true, Some(n)) => concat(
                      text("admin "),
                      escape(n),
                    ),
                    (true, None) => concat(
                      text("admin"),
                    ),
                    (false, _) => concat(
                      text("guest"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_tuple_expression_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Cell(pair: Tuple[String, Int]) -> Html {
                  match pair {
                    (label, _) => <>{label}</>,
                  }
                }
                fn Main() -> Html {
                  <Cell pair={("a", 1)}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Cell(pair: Tuple[String, Int]) -> Html {
                  match pair {
                    (label, _) => concat(
                      escape(label),
                    ),
                  }
                }

                fn Main() -> Html {
                  Cell(pair: ("a", 1))
                }
            "#]],
        );
    }

    #[test]
    fn accepts_tuple_expression_with_element_types_inferred_from_context() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Cell(pair: Tuple[Option[String], Array[Int]]) -> Html {
                  match pair {
                    (label, _) => match label {
                      Some(l) => <>{l}</>,
                      None => <></>,
                    },
                  }
                }
                fn Main() -> Html {
                  <Cell pair={(None, [])}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Cell(pair: Tuple[Option[String], Array[Int]]) -> Html {
                  match pair {
                    (label, _) => match label {
                      Some(l) => concat(
                        escape(l),
                      ),
                      None => concat(),
                    },
                  }
                }

                fn Main() -> Html {
                  Cell(pair: (None, []))
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_with_optional_tuple_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Cell(pair?: Tuple[String, Int] = ("a", 1)) -> Html {
                  match pair {
                    (label, _) => <>{label}</>,
                  }
                }
                fn Main() -> Html {
                  <Cell/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Cell(pair: Tuple[String, Int]) -> Html {
                  match pair {
                    (label, _) => concat(
                      escape(label),
                    ),
                  }
                }

                fn Main() -> Html {
                  Cell(pair: ("a", 1))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_expression_argument_with_wrong_element_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Cell(pair: Tuple[String, Int]) -> Html {
                  match pair {
                    (label, _) => <>{label}</>,
                  }
                }
                fn Main() -> Html {
                  <Cell pair={("a", "b")}/>
                }
            "#},
            expect![[r#"
                error: Expected Tuple[String, Int] got Tuple[String, String]
                  --> main.hop (line 7, col 15)
                6 | fn Main() -> Html {
                7 |   <Cell pair={("a", "b")}/>
                  |               ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_expression_argument_with_wrong_arity() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Cell(pair: Tuple[String, Int]) -> Html {
                  match pair {
                    (label, _) => <>{label}</>,
                  }
                }
                fn Main() -> Html {
                  <Cell pair={("a", 1, true)}/>
                }
            "#},
            expect![[r#"
                error: Expected Tuple[String, Int] got Tuple[String, Int, Bool]
                  --> main.hop (line 7, col 15)
                6 | fn Main() -> Html {
                7 |   <Cell pair={("a", 1, true)}/>
                  |               ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_inferring_empty_array_in_tuple_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let pair = (1, []);
                  match pair {
                    (n, _) => <>{n.to_string()}</>,
                  }
                }
            "#},
            expect![[r#"
                error: Cannot infer type of []
                  --> main.hop (line 2, col 18)
                1 | fn Main() -> Html {
                2 |   let pair = (1, []);
                  |                  ^^
            "#]],
        );
    }

    #[test]
    fn rejects_tuple_expression_in_text_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <div>{("a", "b")}</div>
                }
            "#},
            expect![[r#"
                error: Expected String or Html got Tuple[String, String]
                  --> main.hop (line 2, col 9)
                1 | fn Main() -> Html {
                2 |   <div>{("a", "b")}</div>
                  |         ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_undefined_function_without_flagging_imports_in_its_arguments() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub record User {name: String}
                -- main.hop --
                import other::User
                fn Main() -> Html {
                  <>{missing(User {name: "x"})}</>
                }
            "#},
            expect![[r#"
                error: Function missing is not defined
                  --> main.hop (line 3, col 6)
                2 | fn Main() -> Html {
                3 |   <>{missing(User {name: "x"})}</>
                  |      ^^^^^^^
            "#]],
        );
    }
    #[test]
    fn accepts_functions_in_different_modules_to_have_same_name() {
        accept(
            indoc! {r#"
                -- other.hop --
                fn Foo() -> Html {<></>}

                -- main.hop --
                fn Foo() -> Html {<></>}
            "#},
            expect![[r#"
                -- other.hop --
                fn Foo() -> Html {
                  concat()
                }

                -- main.hop --
                fn Foo() -> Html {
                  concat()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_children_are_passed_to_function_that_does_not_accept_them() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                    <strong>No children parameter here</strong>
                }

                fn Bar() -> Html {
                    <Main>
                        This function has no children parameter
                    </Main>
                }
            "#},
            expect![[r#"
                error: Function Main does not accept argument 'children'
                  --> main.hop (line 7, col 9)
                6 |     <Main>
                7 |         This function has no children parameter
                  |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_empty_content_for_function_that_does_not_accept_children() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                    <strong>No children parameter here</strong>
                }

                fn Bar() -> Html {
                    <>
                        <Main></Main>
                        <Main>
                        </Main>
                    </>
                }
            "#},
            expect![[r#"
                error: Function Main does not accept argument 'children'
                  --> main.hop (line 7, col 17)
                 6 |     <>
                 7 |         <Main></Main>
                   |                 ^^^^

                error: Function Main does not accept argument 'children'
                  --> main.hop (line 9, col 11)
                 8 |         <Main>
                 9 |         </Main>
                   |           ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_content_when_children_parameter_is_not_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(children: String) -> Html {
                    <strong>{children}</strong>
                }

                fn Bar() -> Html {
                    <Main>
                        text
                    </Main>
                }
            "#},
            expect![[r#"
                error: Expected String got Html
                  --> main.hop (line 7, col 9)
                6 |     <Main>
                7 |         text
                  |         ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_children_are_passed_to_an_imported_function_that_does_not_accept_them() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub fn Foo() -> Html {
                    <strong>No children parameter here</strong>
                }
                -- main.hop --
                import other::Foo

                fn Bar() -> Html {
                    <Foo>
                        This function has no children parameter
                    </Foo>
                }
            "#},
            expect![[r#"
                error: Function Foo does not accept argument 'children'
                  --> main.hop (line 5, col 9)
                4 |     <Foo>
                5 |         This function has no children parameter
                  |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_variable_shadows_a_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Items {
                  foo: Array[String],
                }

                fn Main(items: Items) -> Html {
                  for items in items.foo {
                    <></>
                  }
                }
            "#},
            expect![[r#"
                error: Variable items is already defined
                  --> main.hop (line 6, col 7)
                5 | fn Main(items: Items) -> Html {
                6 |   for items in items.foo {
                  |       ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_variable_shadows_another_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Items {
                  a: Array[String],
                  b: Array[String],
                }

                fn Main(items: Items) -> Html {
                  for item in items.a {
                    for item in items.b {
                      <div>{item}</div>
                    }
                  }
                }
            "#},
            expect![[r#"
                error: Variable item is already defined
                  --> main.hop (line 8, col 9)
                 7 |   for item in items.a {
                 8 |     for item in items.b {
                   |         ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_undefined_variable_is_referenced() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  active: Bool,
                }

                fn Main(params: Array[Item]) -> Html {
                  <>
                  	{for item in params {
                  	  match item.active {
                  	    true => <></>,
                  	    false => <></>,
                  	  }
                  	}}
                  	{match item.active {
                  	  true => <></>,
                  	  false => <></>,
                  	}}
                  </>
                }
            "#},
            expect![[r#"
                error: Undefined variable: item
                  --> main.hop (line 13, col 11)
                12 |       }}
                13 |       {match item.active {
                   |              ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_loop_variable_is_unused() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  for item in items {
                    <></>
                  }
                }
            "#},
            expect![[r#"
                warning: Unused variable item
                  --> main.hop (line 2, col 7)
                1 | fn Main(items: Array[String]) -> Html {
                2 |   for item in items {
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_unused_variable_in_the_second_of_two_loops() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  <>
                    {for item in items {
                      <div>{item}</div>
                    }}
                    {for item in items {
                      <></>
                    }}
                  </>
                }
            "#},
            expect![[r#"
                warning: Unused variable item
                  --> main.hop (line 6, col 10)
                 5 |     }}
                 6 |     {for item in items {
                   |          ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_unused_variable_in_the_first_of_two_loops() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  <>
                    {for item in items {
                      <></>
                    }}
                    {for item in items {
                      <div>{item}</div>
                    }}
                  </>
                }
            "#},
            expect![[r#"
                warning: Unused variable item
                  --> main.hop (line 3, col 10)
                 2 |   <>
                 3 |     {for item in items {
                   |          ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_parameter_is_unused() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Bar(p: String) -> Html {
                  <div>
                  </div>
                }
            "#},
            expect![[r#"
                warning: Unused variable p
                  --> main.hop (line 1, col 8)
                1 | fn Bar(p: String) -> Html {
                  |        ^
            "#]],
        );
    }

    #[test]
    fn rejects_when_one_of_two_function_parameters_is_unused() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Bar(p: String, s: String) -> Html {
                  <div>
                  	{s}
                  </div>
                }
            "#},
            expect![[r#"
                warning: Unused variable p
                  --> main.hop (line 1, col 8)
                1 | fn Bar(p: String, s: String) -> Html {
                  |        ^
            "#]],
        );
    }

    #[test]
    fn accepts_function_arguments_to_be_passed_in_any_order() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(a: Bool, b: String) -> Html {
                  match a {
                    true => <div>{b}</div>,
                    false => <></>,
                  }
                }
                fn Foo() -> Html {
                  <Main b="foo" a={true}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo() -> Html {
                  Main(a: true, b: "foo")
                }

                fn Main(a: Bool, b: String) -> Html {
                  match a {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(b),
                      ),
                    ),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_is_missing_an_argument() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(a: Bool, b: String) -> Html {
                  match a {
                    true => <div>{b}</div>,
                    false => <></>,
                  }
                }
                fn Foo() -> Html {
                  <Main b="foo"/>
                }
            "#},
            expect![[r#"
                error: Function Main requires arguments: a
                  --> main.hop (line 8, col 4)
                7 | fn Foo() -> Html {
                8 |   <Main b="foo"/>
                  |    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_is_passed_an_extra_argument() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(a: String) -> Html {
                  <>
                    {a}
                  </>
                }
                fn Foo() -> Html {
                    <Main a="" b={1}/>
                }
            "#},
            expect![[r#"
                error: Function Main does not accept argument 'b'
                  --> main.hop (line 7, col 16)
                6 | fn Foo() -> Html {
                7 |     <Main a="" b={1}/>
                  |                ^
            "#]],
        );
    }

    #[test]
    fn rejects_when_no_arguments_are_passed_to_function_that_requires_them() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(a: Bool, b: String) -> Html {
                  match a {
                    true => <div>{b}</div>,
                    false => <></>,
                  }
                }
                fn Foo() -> Html {
                  <Main />
                }
            "#},
            expect![[r#"
                error: Function Main requires arguments: a, b
                  --> main.hop (line 8, col 4)
                7 | fn Foo() -> Html {
                8 |   <Main />
                  |    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_arguments_are_passed_to_function_that_does_not_accept_them() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <>
                    hello world
                  </>
                }
                fn Foo() -> Html {
                  <Main a="foo" />
                }
            "#},
            expect![[r#"
                error: Function Main does not accept argument 'a'
                  --> main.hop (line 7, col 9)
                6 | fn Foo() -> Html {
                7 |   <Main a="foo" />
                  |         ^
            "#]],
        );
    }

    #[test]
    fn rejects_when_iterating_over_a_bool() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  k: Bool
                }
                fn Main(params: Array[Item]) -> Html {
                  <>
                  	{for item in params {
                  		match item.k {
                  		  true => <>ok!</>,
                  		  false => <></>,
                  		}
                  	}}
                  	{for item in params {
                  		for inner in item.k {
                  			<div>{inner}</div>
                  		}
                  	}}
                  </>
                }
            "#},
            expect![[r#"
                error: Expected Array[...] got Bool
                  --> main.hop (line 13, col 18)
                12 |       {for item in params {
                13 |           for inner in item.k {
                   |                        ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_with_string_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(params: String) -> Html {
                	<div>{params}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(params: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(params),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_with_bool_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn ToggleComp(enabled: Bool) -> Html {
                  match enabled {
                    true => <div>Enabled</div>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn ToggleComp(enabled: Bool) -> Html {
                  match enabled {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Enabled"),
                      ),
                    ),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_with_float_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn CounterComp(count: Float) -> Html {
                  match count < 1.0 {
                    true => <div>Zero</div>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn CounterComp(count: Float) -> Html {
                  match lt(count, 1) {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Zero"),
                      ),
                    ),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_with_record_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  active: Bool,
                  name: Bool,
                }
                record Settings {
                  items: Array[Item],
                }

                fn Main(params: Settings) -> Html {
                	for item in params.items {
                		<>
                		{match item.active {
                		  true => <></>,
                		  false => <></>,
                		}}
                		{match item.name {
                		  true => <></>,
                		  false => <></>,
                		}}
                		</>
                	}
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(params: Settings) -> Html {
                  for item in params.items {
                    concat(
                      match item.active {
                        true => concat(),
                        false => concat(),
                      },
                      match item.name {
                        true => concat(),
                        false => concat(),
                      },
                    )
                  }
                }

                -- type registry --
                record Item {
                  active: Bool,
                  name: Bool,
                }

                record Settings {
                  items: Array[Item],
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_with_array_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn ListComp(items: Array[String]) -> Html {
                	for item in items {
                		<div>{item}</div>
                	}
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn ListComp(items: Array[String]) -> Html {
                  for item in items {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(item),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_strings_to_be_used_in_equals_expression() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Settings {
                  x: String,
                  y: String,
                }

                fn Main(params: Settings) -> Html {
                  match params.x == params.y {
                    true => <div>Values are equal</div>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(params: Settings) -> Html {
                  match eq(params.x, params.y) {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Values are equal"),
                      ),
                    ),
                    false => concat(),
                  }
                }

                -- type registry --
                record Settings {
                  x: String,
                  y: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_multiple_loops_to_use_same_variable_name() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  a: Bool,
                  b: Bool,
                }

                fn Main(params: Array[Item]) -> Html {
                  <>
                  	{for j in params {
                  		match j.a {
                  		  true => <></>,
                  		  false => <></>,
                  		}
                  	}}
                  	{for j in params {
                  		match j.b {
                  		  true => <></>,
                  		  false => <></>,
                  		}
                  	}}
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(params: Array[Item]) -> Html {
                  concat(
                    for j in params {
                      match j.a {
                        true => concat(),
                        false => concat(),
                      }
                    },
                    for j in params {
                      match j.b {
                        true => concat(),
                        false => concat(),
                      }
                    },
                  )
                }

                -- type registry --
                record Item {
                  a: Bool,
                  b: Bool,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_iteration_over_array() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(i: Array[Bool]) -> Html {
                	for j in i {
                		match j {
                		  true => <></>,
                		  false => <></>,
                		}
                	}
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(i: Array[Bool]) -> Html {
                  for j in i {
                    match j {
                      true => concat(),
                      false => concat(),
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_iteration_over_nested_array() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(i: Array[Array[Bool]]) -> Html {
                	for j in i {
                		for k in j {
                			match k {
                			  true => <>ok!</>,
                			  false => <></>,
                			}
                		}
                	}
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(i: Array[Array[Bool]]) -> Html {
                  for j in i {
                    for k in j {
                      match k {
                        true => concat(
                          text("ok!"),
                        ),
                        false => concat(),
                      }
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_functions_to_call_each_other_in_a_chain() {
        accept(
            indoc! {r#"
                -- a/bar.hop --
                pub record Config {
                  enabled: Bool,
                  title: String,
                }

                pub fn WidgetComp(config: Config) -> Html {
                  match config.enabled {
                    true => <div>{config.title}</div>,
                    false => <></>,
                  }
                }

                -- foo.hop --
                import a::bar::WidgetComp
                import a::bar::Config

                pub record Data {
                  items: Array[Config],
                }

                pub fn PanelComp(data: Data) -> Html {
                  for item in data.items {
                    <WidgetComp config={item}/>
                  }
                }

                -- main.hop --
                import foo::PanelComp
                import foo::Data

                record Dashboard {
                  items: Array[Data],
                }
                record Settings {
                  dashboard: Data,
                }

                fn Main(settings: Settings) -> Html {
                  <PanelComp data={settings.dashboard}/>
                }
            "#},
            expect![[r#"
                -- a/bar.hop --
                fn WidgetComp(config: Config) -> Html {
                  match config.enabled {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(config.title),
                      ),
                    ),
                    false => concat(),
                  }
                }

                -- foo.hop --
                fn PanelComp(data: Data) -> Html {
                  for item in data.items {
                    WidgetComp(config: item)
                  }
                }

                -- main.hop --
                fn Main(settings: Settings) -> Html {
                  PanelComp(data: settings.dashboard)
                }

                -- type registry --
                record Config {
                  enabled: Bool,
                  title: String,
                }

                record Data {
                  items: Array[Config],
                }

                record Dashboard {
                  items: Array[Data],
                }

                record Settings {
                  dashboard: Data,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_different_types_with_same_name_are_used_in_place_of_eachother() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub record User {
                    name: String,
                }

                pub fn FooComp(user: User) -> Html {
                    <div>{user.name}</div>
                }

                -- bar.hop --
                pub record User {
                    email: String,
                }

                pub fn BarComp(user: User) -> Html {
                    <div>{user.email}</div>
                }

                -- main.hop --
                import foo::FooComp
                import bar::BarComp
                import foo::User

                fn Main(user: User) -> Html {
                  <>
                      <FooComp user={user}/>
                      <BarComp user={user}/>
                  </>
                }
            "#},
            expect![[r#"
                error: Expected User got User (these are different types with the same name)
                  --> main.hop (line 8, col 22)
                 7 |       <FooComp user={user}/>
                 8 |       <BarComp user={user}/>
                   |                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_identical_types_in_different_modules_are_used_in_place_of_eachother() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub record User {
                    name: String,
                    age: Int,
                }

                pub fn FooComp(user: User) -> Html {
                    <div>{user.name}</div>
                }

                -- bar.hop --
                pub record User {
                    name: String,
                    age: Int,
                }

                pub fn BarComp(user: User) -> Html {
                    <div>{user.name}</div>
                }

                -- main.hop --
                import foo::FooComp
                import bar::BarComp
                import foo::User

                fn Main(user: User) -> Html {
                  <>
                      <FooComp user={user}/>
                      <BarComp user={user}/>
                  </>
                }
            "#},
            expect![[r#"
                error: Expected User got User (these are different types with the same name)
                  --> main.hop (line 8, col 22)
                 7 |       <FooComp user={user}/>
                 8 |       <BarComp user={user}/>
                   |                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_arrays_of_different_types_with_same_name_are_used_in_place_of_eachother() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub record User {
                    name: String,
                }

                -- bar.hop --
                pub record User {
                    name: String,
                }

                pub fn BarComp(users: Array[User]) -> Html {
                    for user in users { <>{user.name}</> }
                }

                -- main.hop --
                import bar::BarComp
                import foo::User

                fn Main(users: Array[User]) -> Html {
                  <BarComp users={users}/>
                }
            "#},
            expect![[r#"
                error: Expected Array[User] got Array[User] (these are different types with the same name)
                  --> main.hop (line 5, col 19)
                4 | fn Main(users: Array[User]) -> Html {
                5 |   <BarComp users={users}/>
                  |                   ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_types_that_print_differently_without_same_name_note() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub record User {
                    name: String,
                }

                -- bar.hop --
                pub record User {
                    name: String,
                }

                pub fn BarComp(user: Option[User]) -> Html {
                    match user {
                        Some(u) => <>{u.name}</>,
                        None => <>nobody</>,
                    }
                }

                -- main.hop --
                import bar::BarComp
                import foo::User

                fn Main(users: Array[User]) -> Html {
                  <BarComp user={users}/>
                }
            "#},
            expect![[r#"
                error: Expected Option[User] got Array[User]
                  --> main.hop (line 5, col 18)
                4 | fn Main(users: Array[User]) -> Html {
                5 |   <BarComp user={users}/>
                  |                  ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_expressions_to_be_used_as_attributes() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User {url: String, theme: String}
                fn Main(user: User) -> Html {
                  <a href={user.url} class={user.theme}>Link</a>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  element(
                    tag: "a",
                    attrs: [
                      href: escape(user.url),
                      class: escape(user.theme),
                    ],
                    children: concat(
                      text("Link"),
                    ),
                  )
                }

                -- type registry --
                record User {
                  url: String,
                  theme: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_children_to_be_passed_to_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(children: Html) -> Html {
                    <strong>
                        {children}
                    </strong>
                }

                fn Bar() -> Html {
                    <Main>
                        Here's the content for the children
                    </Main>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Bar() -> Html {
                  Main(children: concat(
                    text("Here's the content for the children"),
                  ))
                }

                fn Main(children: Html) -> Html {
                  element(
                    tag: "strong",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_field_access_is_performed_on_array() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(params: Array[String]) -> Html {
                  <>
                  	{for x in params {
                  		<>{x}</>
                  	}}
                  	{for y in params.foo {
                  		<>{y}</>
                  	}}
                  </>
                }
            "#},
            expect![[r#"
                error: Array[String] can not be used as a record
                  --> main.hop (line 6, col 14)
                 5 |       }}
                 6 |       {for y in params.foo {
                   |                 ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_when_records_are_used_in_equals_expression() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Settings {
                  foo: String,
                }
                fn Main(p1: Settings, p2: Settings) -> Html {
                  match p1 == p2 {
                    true => <>eq 2</>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(p1: Settings, p2: Settings) -> Html {
                  match eq(p1, p2) {
                    true => concat(
                      text("eq 2"),
                    ),
                    false => concat(),
                  }
                }

                -- type registry --
                record Settings {
                  foo: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_array_compared_to_empty_array_with_not_equals() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(xs: Array[Int]) -> Html {
                  match xs != [] {
                    true => <>nonempty</>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(xs: Array[Int]) -> Html {
                  match not_eq(xs, []) {
                    true => concat(
                      text("nonempty"),
                    ),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_both_operands_of_equals_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  match a == b {
                    true => <>eq</>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                error: Undefined variable: a
                  --> main.hop (line 2, col 9)
                1 | fn Main() -> Html {
                2 |   match a == b {
                  |         ^

                error: Undefined variable: b
                  --> main.hop (line 2, col 14)
                1 | fn Main() -> Html {
                2 |   match a == b {
                  |              ^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_int_is_passed_to_function_that_accepts_string() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn StringComp(message: String) -> Html {
                	<div>{message}</div>
                }
                fn Main() -> Html {
                	<StringComp message={42}/>
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 5, col 23)
                4 | fn Main() -> Html {
                5 |     <StringComp message={42}/>
                  |                          ^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_empty_string_is_passed_to_function_that_accepts_bool() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn ToggleComp(enabled: Bool) -> Html {
                  match enabled {
                    true => <div>Enabled</div>,
                    false => <></>,
                  }
                }
                fn Main() -> Html {
                	<ToggleComp enabled=""/>
                }
            "#},
            expect![[r#"
                error: Expected Bool got String
                  --> main.hop (line 8, col 22)
                7 | fn Main() -> Html {
                8 |     <ToggleComp enabled=""/>
                  |                         ^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_string_is_passed_to_function_that_accepts_bool() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn ToggleComp(enabled: Bool) -> Html {
                  match enabled {
                    true => <div>Enabled</div>,
                    false => <></>,
                  }
                }
                fn Main() -> Html {
                	<ToggleComp enabled="not a boolean"/>
                }
            "#},
            expect![[r#"
                error: Expected Bool got String
                  --> main.hop (line 8, col 22)
                7 | fn Main() -> Html {
                8 |     <ToggleComp enabled="not a boolean"/>
                  |                         ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_type_error_occurs_in_an_argument_list() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(a: String, b: String) -> Html {
                  <>
                    {a} {b}
                  </>
                }
                fn Foo() -> Html {
                    <Main a={1 == ""} b={1 == ""}/>
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 7, col 19)
                6 | fn Foo() -> Html {
                7 |     <Main a={1 == ""} b={1 == ""}/>
                  |                   ^^

                error: Expected Int got String
                  --> main.hop (line 7, col 31)
                6 | fn Foo() -> Html {
                7 |     <Main a={1 == ""} b={1 == ""}/>
                  |                               ^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_iterating_over_empty_array() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                    for x in [] {
                      <>not ok</>
                    }
                }
            "#},
            expect![[r#"
                error: Cannot infer type of []
                  --> main.hop (line 2, col 14)
                1 | fn Main() -> Html {
                2 |     for x in [] {
                  |              ^^
            "#]],
        );
    }

    #[test]
    fn accepts_empty_array_with_type_inferred_from_function_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn ListItems(items: Array[String]) -> Html {
                    for item in items {
                        <li>{item}</li>
                    }
                }
                fn Main() -> Html {
                    <ListItems items={[]}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn ListItems(items: Array[String]) -> Html {
                  for item in items {
                    element(
                      tag: "li",
                      attrs: [],
                      children: concat(
                        escape(item),
                      ),
                    )
                  }
                }

                fn Main() -> Html {
                  ListItems(items: [])
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_using_bool_in_text_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <>
                      {false}
                  </>
                }
            "#},
            expect![[r#"
                error: Expected String or Html got Bool
                  --> main.hop (line 3, col 8)
                2 |   <>
                3 |       {false}
                  |        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_undefined_type_is_used_in_parameter_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                error: Type 'User' is not defined
                  --> main.hop (line 1, col 15)
                1 | fn Main(user: User) -> Html {
                  |               ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_undefined_type_is_used_in_nested_parameter_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(users: Array[User]) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                error: Type 'User' is not defined
                  --> main.hop (line 1, col 22)
                1 | fn Main(users: Array[User]) -> Html {
                  |                      ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_when_a_record_references_itself() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User {
                  name: String,
                  friend: User,
                }

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  concat()
                }

                -- type registry --
                record User {
                  name: String,
                  friend: User,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_when_referencing_a_record_defined_below() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User {
                  address: Address,
                }
                record Address {
                  city: String,
                }

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  concat()
                }

                -- type registry --
                record Address {
                  city: String,
                }

                record User {
                  address: Address,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_accessing_a_record_field() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User {name: String}
                fn Main(user: User) -> Html {
                    <div>{user.name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(user.name),
                    ),
                  )
                }

                -- type registry --
                record User {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_accessing_a_nested_record_field() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Address {city: String}
                record User {name: String, address: Address}
                fn Main(user: User) -> Html {
                    <div>{user.address.city}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(user.address.city),
                    ),
                  )
                }

                -- type registry --
                record Address {
                  city: String,
                }

                record User {
                  name: String,
                  address: Address,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_accessing_a_deeply_nested_record_field() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Theme {dark: Bool}
                record UI {theme: Theme}
                record Users {enabled: Bool}
                record Endpoints {users: Users}
                record API {endpoints: Endpoints}
                record Connection {ssl: Bool}
                record Database {connection: Connection}
                record App {ui: UI, api: API, database: Database}
                record Settings {app: App}
                fn Main(params: Settings) -> Html {
                  <>
                  	{match params.app.ui.theme.dark {
                  	  true => <>ok!</>,
                  	  false => <></>,
                  	}}
                  	{match params.app.api.endpoints.users.enabled {
                  	  true => <>ok!</>,
                  	  false => <></>,
                  	}}
                  	{match params.app.database.connection.ssl {
                  	  true => <>ok!</>,
                  	  false => <></>,
                  	}}
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(params: Settings) -> Html {
                  concat(
                    match params.app.ui.theme.dark {
                      true => concat(
                        text("ok!"),
                      ),
                      false => concat(),
                    },
                    match params.app.api.endpoints.users.enabled {
                      true => concat(
                        text("ok!"),
                      ),
                      false => concat(),
                    },
                    match params.app.database.connection.ssl {
                      true => concat(
                        text("ok!"),
                      ),
                      false => concat(),
                    },
                  )
                }

                -- type registry --
                record API {
                  endpoints: Endpoints,
                }

                record App {
                  ui: UI,
                  api: API,
                  database: Database,
                }

                record Connection {
                  ssl: Bool,
                }

                record Database {
                  connection: Connection,
                }

                record Endpoints {
                  users: Users,
                }

                record Settings {
                  app: App,
                }

                record Theme {
                  dark: Bool,
                }

                record UI {
                  theme: Theme,
                }

                record Users {
                  enabled: Bool,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_nonexistent_field_is_accessed_on_record() {
        reject(
            indoc! {r#"
                -- main.hop --
                record User {name: String}
                fn Main(user: User) -> Html {
                    <div>{user.email}</div>
                }
            "#},
            expect![[r#"
                error: Field 'email' not found in record 'User'
                  --> main.hop (line 3, col 11)
                2 | fn Main(user: User) -> Html {
                3 |     <div>{user.email}</div>
                  |           ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_trying_to_import_from_wrong_module() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub record User {name: String}
                fn Foo() -> Html {<></>}

                -- bar.hop --
                import foo::User
                fn Bar() -> Html {<></>}

                -- baz.hop --
                import bar::User
                fn Baz() -> Html {<></>}
            "#},
            expect![[r#"
                warning: Unused import 'User'
                  --> bar.hop (line 1, col 1)
                1 | import foo::User
                  | ^^^^^^^^^^^^^^^^

                error: Module bar does not declare User
                  --> baz.hop (line 1, col 13)
                1 | import bar::User
                  |             ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_import_and_use_of_records_declared_in_other_modules() {
        accept(
            indoc! {r#"
                -- foo.hop --
                pub record Address {
                  city: String,
                }

                fn Foo() -> Html {<></>}
                -- bar.hop --
                import foo::Address

                pub record User {
                  name: String,
                  address: Address,
                }

                pub fn Bar(user: User) -> Html {
                    <div>{user.address.city}</div>
                }
                -- baz.hop --
                import bar::Bar
                import bar::User
                import foo::Address
                fn Baz() -> Html {
                    <Bar user={User{name: "Alice", address: Address{city: "NYC"}}} />
                }
            "#},
            expect![[r#"
                -- foo.hop --
                fn Foo() -> Html {
                  concat()
                }

                -- bar.hop --
                fn Bar(user: User) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(user.address.city),
                    ),
                  )
                }

                -- baz.hop --
                fn Baz() -> Html {
                  Bar(user: User {name: "Alice", address: Address {city: "NYC"}})
                }

                -- type registry --
                record User {
                  name: String,
                  address: Address,
                }

                record Address {
                  city: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_import_and_use_of_enums_declared_in_other_modules() {
        accept(
            indoc! {r#"
                -- colors.hop --
                pub enum Color {
                    Red,
                    Green,
                    Blue,
                }

                pub fn ColorDisplay(color: Color) -> Html {
                    <div>{match color {
                        Color::Red => "red",
                        Color::Green => "green",
                        Color::Blue => "blue",
                    }}</div>
                }

                -- main.hop --
                import colors::Color
                import colors::ColorDisplay

                fn Main() -> Html {
                    <ColorDisplay color={Color::Red}/>
                }
            "#},
            expect![[r#"
                -- colors.hop --
                fn ColorDisplay(color: Color) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(match color {
                        Color::Red => "red",
                        Color::Green => "green",
                        Color::Blue => "blue",
                      }),
                    ),
                  )
                }

                -- main.hop --
                fn Main() -> Html {
                  ColorDisplay(color: Color::Red)
                }

                -- type registry --
                enum Color {
                  Red,
                  Green,
                  Blue,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_broken_record_without_cascading_to_references() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Broken {
                    bad: Missing,
                    good: String,
                }

                fn Main(b: Broken) -> Html {
                    <div>{b.good}</div>
                }
            "#},
            expect![[r#"
                error: Type 'Missing' is not defined
                  --> main.hop (line 2, col 10)
                1 | record Broken {
                2 |     bad: Missing,
                  |          ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_broken_enum_without_cascading_to_references() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Status {
                    Bad{value: Missing},
                    Good{label: String},
                }

                fn Main(s: Status) -> Html {
                    match s {
                        Status::Bad{} => <>bad</>,
                        Status::Good{label} => <>{label}</>,
                    }
                }
            "#},
            expect![[r#"
                error: Type 'Missing' is not defined
                  --> main.hop (line 2, col 16)
                 1 | enum Status {
                 2 |     Bad{value: Missing},
                   |                ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_type_in_record_declaration_is_not_defined() {
        reject(
            indoc! {r#"
                -- hop/button.hop --
                pub fn Button() -> Html {<></>}
                -- hop/input.hop --
                pub fn Input() -> Html {<></>}
                -- main.hop --
                import hop::button::Button
                import hop::input::Input

                record Page {
                  id: Str
                }
            "#},
            expect![[r#"
                warning: Unused import 'Button'
                  --> main.hop (line 1, col 1)
                1 | import hop::button::Button
                  | ^^^^^^^^^^^^^^^^^^^^^^^^^^

                warning: Unused import 'Input'
                  --> main.hop (line 2, col 1)
                1 | import hop::button::Button
                2 | import hop::input::Input
                  | ^^^^^^^^^^^^^^^^^^^^^^^^

                error: Type 'Str' is not defined
                  --> main.hop (line 5, col 7)
                4 | record Page {
                5 |   id: Str
                  |       ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_function_declaration_with_enum_equality() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Color {Red, Green, Blue}

                fn Main(a: Color, b: Color) -> Html {
                    match a == b {
                      true => <></>,
                      false => <></>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(a: Color, b: Color) -> Html {
                  match eq(a, b) {
                    true => concat(),
                    false => concat(),
                  }
                }

                -- type registry --
                enum Color {
                  Red,
                  Green,
                  Blue,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_in_text_interpolation() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Color {
                    Red,
                    Green,
                    Blue,
                }

                fn Main(color: Color) -> Html {
                    <div>{match color {
                        Color::Red => "red",
                        Color::Green => "green",
                        Color::Blue => "blue",
                    }}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(color: Color) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(match color {
                        Color::Red => "red",
                        Color::Green => "green",
                        Color::Blue => "blue",
                      }),
                    ),
                  )
                }

                -- type registry --
                enum Color {
                  Red,
                  Green,
                  Blue,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_match_expression_with_non_enum_subject() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(ratio: Float) -> Html {
                    <div>{match ratio {Color::Red => "red"}}</div>
                }
            "#},
            expect![[r#"
                error: Match is not implemented for type Float
                  --> main.hop (line 2, col 17)
                1 | fn Main(ratio: Float) -> Html {
                2 |     <div>{match ratio {Color::Red => "red"}}</div>
                  |                 ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_expression_with_mismatched_arm_types() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Color {
                    Red,
                    Green,
                }

                fn Main(color: Color) -> Html {
                    <div>{match color {
                        Color::Red => "red",
                        Color::Green => 42,
                    }}</div>
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 9, col 25)
                 8 |         Color::Red => "red",
                 9 |         Color::Green => 42,
                   |                         ^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_expression_with_missing_variant() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Color {
                    Red,
                    Green,
                    Blue,
                }

                fn Main(color: Color) -> Html {
                    <div>{match color {
                        Color::Red => "red",
                        Color::Green => "green",
                    }}</div>
                }
            "#},
            expect![[r#"
                error: Missing pattern(s) Color::Blue
                  --> main.hop (line 8, col 17)
                 7 | fn Main(color: Color) -> Html {
                 8 |     <div>{match color {
                   |                 ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_expression_with_wrong_enum_pattern() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Color {
                    Red,
                    Green,
                }

                enum Size {
                    Small,
                    Large,
                }

                fn Main(color: Color) -> Html {
                    <div>{match color {
                        Color::Red => "red",
                        Size::Small => "small",
                    }}</div>
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Color
                  --> main.hop (line 14, col 9)
                13 |         Color::Red => "red",
                14 |         Size::Small => "small",
                   |         ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_pattern_naming_a_different_enum_with_the_same_name() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub enum Color {Red, Green}
                -- bar.hop --
                pub enum Color {Red, Blue}
                pub record Holder {color: Color}
                -- main.hop --
                import foo::Color
                import bar::Holder
                fn Main(holder: Holder, color: Color) -> Html {
                  <>
                    {match color {Color::Red => "red", Color::Green => "green"}}
                    {match holder.color {Color::Red => "red", Color::Blue => "blue"}}
                  </>
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Color
                  --> main.hop (line 6, col 26)
                5 |     {match color {Color::Red => "red", Color::Green => "green"}}
                6 |     {match holder.color {Color::Red => "red", Color::Blue => "blue"}}
                  |                          ^^^^^^^^^^

                error: Pattern does not match type Color
                  --> main.hop (line 6, col 47)
                5 |     {match color {Color::Red => "red", Color::Green => "green"}}
                6 |     {match holder.color {Color::Red => "red", Color::Blue => "blue"}}
                  |                                               ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_enum_pattern_naming_an_enum_that_is_not_imported() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub enum Color {Red, Blue}
                pub record Holder {color: Color}
                -- main.hop --
                import other::Holder
                fn Main(holder: Holder) -> Html {
                  <>{match holder.color {Color::Red => "red", Color::Blue => "blue"}}</>
                }
            "#},
            expect![[r#"
                error: Type 'Color' is not defined
                  --> main.hop (line 3, col 26)
                2 | fn Main(holder: Holder) -> Html {
                3 |   <>{match holder.color {Color::Red => "red", Color::Blue => "blue"}}</>
                  |                          ^^^^^

                error: Type 'Color' is not defined
                  --> main.hop (line 3, col 47)
                2 | fn Main(holder: Holder) -> Html {
                3 |   <>{match holder.color {Color::Red => "red", Color::Blue => "blue"}}</>
                  |                                               ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_naming_a_different_record_with_the_same_name() {
        reject(
            indoc! {r#"
                -- foo.hop --
                pub record User {name: String}
                -- bar.hop --
                pub record User {name: String}
                pub record Account {user: User}
                -- main.hop --
                import foo::User
                import bar::Account
                fn Main(account: Account, user: User) -> Html {
                  <>
                    {match user {User {name: n} => n}}
                    {match account.user {User {name: n} => n}}
                  </>
                }
            "#},
            expect![[r#"
                error: Pattern does not match type User
                  --> main.hop (line 6, col 26)
                5 |     {match user {User {name: n} => n}}
                6 |     {match account.user {User {name: n} => n}}
                  |                          ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_pattern_naming_a_record_that_is_not_imported() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub record User {name: String}
                pub record Account {user: User}
                -- main.hop --
                import other::Account
                fn Main(account: Account) -> Html {
                  match account.user {
                    User {name: n} => <>{n}</>,
                  }
                }
            "#},
            expect![[r#"
                error: Type 'User' is not defined
                  --> main.hop (line 4, col 5)
                3 |   match account.user {
                4 |     User {name: n} => <>{n}</>,
                  |     ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_match_expression_with_enum_equality() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Color {
                    Red,
                    Green,
                    Blue,
                }

                fn Main(color: Color) -> Html {
                    match (color == Color::Red) {
                      true => <div>{match color {
                          Color::Red => "red",
                          Color::Green => "green",
                          Color::Blue => "blue",
                      }}</div>,
                      false => <></>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(color: Color) -> Html {
                  match eq(color, Color::Red) {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(match color {
                          Color::Red => "red",
                          Color::Green => "green",
                          Color::Blue => "blue",
                        }),
                      ),
                    ),
                    false => concat(),
                  }
                }

                -- type registry --
                enum Color {
                  Red,
                  Green,
                  Blue,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_enum_as_record_field_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Status {
                    Active,
                    Inactive,
                }

                record User {
                    name: String,
                    status: Status,
                }

                fn Main(user: User) -> Html {
                    <div>{match user.status {
                        Status::Active => "active",
                        Status::Inactive => "inactive",
                    }}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(match user.status {
                        Status::Active => "active",
                        Status::Inactive => "inactive",
                      }),
                    ),
                  )
                }

                -- type registry --
                enum Status {
                  Active,
                  Inactive,
                }

                record User {
                  name: String,
                  status: Status,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_referencing_later_record() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Outer {
                    inner: Inner,
                }

                record Inner {
                    value: String,
                }

                fn Main(o: Outer) -> Html {
                    <div>{o.inner.value}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(o: Outer) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(o.inner.value),
                    ),
                  )
                }

                -- type registry --
                record Inner {
                  value: String,
                }

                record Outer {
                  inner: Inner,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mutually_recursive_records_through_array() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Folder {
                    name: String,
                    files: Array[File],
                }

                record File {
                    name: String,
                    backups: Array[Folder],
                }

                fn Main(root: Folder) -> Html {
                    <div>{root.name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(root: Folder) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(root.name),
                    ),
                  )
                }

                -- type registry --
                record File {
                  name: String,
                  backups: Array[Folder],
                }

                record Folder {
                  name: String,
                  files: Array[File],
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mutually_recursive_record_and_enum() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Node {
                    Leaf{label: String},
                    Branch{children: Array[Tree]},
                }

                record Tree {
                    root: Node,
                }

                fn Main(t: Tree) -> Html {
                    match t.root {
                        Node::Leaf{label} => <>{label}</>,
                        Node::Branch{children} => {
                          for _ in children {
                            <>...</>
                          }
                        },
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(t: Tree) -> Html {
                  match t.root {
                    Node::Leaf {label: label} => concat(
                      escape(label),
                    ),
                    Node::Branch {children: children} => for _ in children {
                      concat(
                        text("..."),
                      )
                    },
                  }
                }

                -- type registry --
                enum Node {
                  Leaf {label: String},
                  Branch {children: Array[Tree]},
                }

                record Tree {
                  root: Node,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_enum_field_in_conditional() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Status {
                    Active,
                    Inactive,
                    Pending,
                }

                record Item {
                    name: String,
                    status: Status,
                }

                fn Main(item: Item) -> Html {
                    match (item.status == Status::Active) {
                      true => <div>Active</div>,
                      false => <></>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(item: Item) -> Html {
                  match eq(item.status, Status::Active) {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Active"),
                      ),
                    ),
                    false => concat(),
                  }
                }

                -- type registry --
                record Item {
                  name: String,
                  status: Status,
                }

                enum Status {
                  Active,
                  Inactive,
                  Pending,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_with_optional_parameter_when_argument_omitted() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name?: String = "World") -> Html {
                  <>
                    Hello, {name}!
                  </>
                }
                fn Main() -> Html {
                  <Greeting />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(name: String) -> Html {
                  concat(
                    text("Hello, "),
                    escape(name),
                    text("!"),
                  )
                }

                fn Main() -> Html {
                  Greeting(name: "World")
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_with_optional_parameter_when_argument_provided() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name?: String = "World") -> Html {
                  <>
                    Hello, {name}!
                  </>
                }
                fn Main() -> Html {
                  <Greeting name="Claude" />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(name: String) -> Html {
                  concat(
                    text("Hello, "),
                    escape(name),
                    text("!"),
                  )
                }

                fn Main() -> Html {
                  Greeting(name: "Claude")
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_with_mixed_required_and_optional_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn UserCard(name: String, role?: String = "user") -> Html {
                  <>
                    {name} ({role})
                  </>
                }
                fn Main() -> Html {
                  <UserCard name="Alice" />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  UserCard(name: "Alice", role: "user")
                }

                fn UserCard(name: String, role: String) -> Html {
                  concat(
                    escape(name),
                    text(" ("),
                    escape(role),
                    text(")"),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_negative_numeric_literals_as_fallback_values() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Offset(dx?: Int = -1, scale?: Float = - 1.5) -> Html {
                  <>
                    {dx.to_string()} {scale.to_int().to_string()}
                  </>
                }
                fn Main() -> Html {
                  <Offset />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  Offset(dx: -1, scale: -1.5)
                }

                fn Offset(dx: Int, scale: Float) -> Html {
                  concat(
                    escape(dx.to_string()),
                    text(" "),
                    escape(scale.to_int().to_string()),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_when_required_param_is_missing_but_optional_param_is_provided() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn UserCard(name: String, role?: String = "user") -> Html {
                  <>
                    {name} ({role})
                  </>
                }
                fn Main() -> Html {
                  <UserCard role="admin" />
                }
            "#},
            expect![[r#"
                error: Function UserCard requires arguments: name
                  --> main.hop (line 7, col 4)
                6 | fn Main() -> Html {
                7 |   <UserCard role="admin" />
                  |    ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_fallback_value_type_does_not_match_parameter_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name?: String = 42) -> Html {
                  <>
                    Hello, {name}!
                  </>
                }
                fn Main() -> Html {
                  <Greeting />
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 1, col 29)
                1 | fn Greeting(name?: String = 42) -> Html {
                  |                             ^^

                error: Function Greeting requires arguments: name
                  --> main.hop (line 7, col 4)
                6 | fn Main() -> Html {
                7 |   <Greeting />
                  |    ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_function_call() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn greeting() -> String {
                    "hi"
                }
                fn Main(msg?: String = greeting()) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable msg
                  --> main.hop (line 4, col 9)
                3 | }
                4 | fn Main(msg?: String = greeting()) -> Html {
                  |         ^^^

                error: Fallback values must be constant
                  --> main.hop (line 4, col 24)
                3 | }
                4 | fn Main(msg?: String = greeting()) -> Html {
                  |                        ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(msg?: String = other) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable msg
                  --> main.hop (line 1, col 9)
                1 | fn Main(msg?: String = other) -> Html {
                  |         ^^^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 24)
                1 | fn Main(msg?: String = other) -> Html {
                  |                        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_referencing_another_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(a: String, b?: String = a) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable a
                  --> main.hop (line 1, col 9)
                1 | fn Main(a: String, b?: String = a) -> Html {
                  |         ^

                warning: Unused variable b
                  --> main.hop (line 1, col 20)
                1 | fn Main(a: String, b?: String = a) -> Html {
                  |                    ^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 33)
                1 | fn Main(a: String, b?: String = a) -> Html {
                  |                                 ^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_method_call() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(msg?: String = "hi".to_uppercase()) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable msg
                  --> main.hop (line 1, col 9)
                1 | fn Main(msg?: String = "hi".to_uppercase()) -> Html {
                  |         ^^^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 24)
                1 | fn Main(msg?: String = "hi".to_uppercase()) -> Html {
                  |                        ^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_binary_operation() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(count?: Int = (1 + 2)) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable count
                  --> main.hop (line 1, col 9)
                1 | fn Main(count?: Int = (1 + 2)) -> Html {
                  |         ^^^^^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 24)
                1 | fn Main(count?: Int = (1 + 2)) -> Html {
                  |                        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_macro_call() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(src?: String = asset!("/logo.png")) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable src
                  --> main.hop (line 1, col 9)
                1 | fn Main(src?: String = asset!("/logo.png")) -> Html {
                  |         ^^^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 24)
                1 | fn Main(src?: String = asset!("/logo.png")) -> Html {
                  |                        ^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_match_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(msg?: String = match true { true => "y", false => "n" }) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable msg
                  --> main.hop (line 1, col 9)
                1 | fn Main(msg?: String = match true { true => "y", false => "n" }) -> Html {
                  |         ^^^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 24)
                1 | fn Main(msg?: String = match true { true => "y", false => "n" }) -> Html {
                  |                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_record_spread() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Config { name: String }
                fn Main(config?: Config = Config{...base, name: "x"}) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable config
                  --> main.hop (line 2, col 9)
                1 | record Config { name: String }
                2 | fn Main(config?: Config = Config{...base, name: "x"}) -> Html {
                  |         ^^^^^^

                error: Fallback values must be constant
                  --> main.hop (line 2, col 27)
                1 | record Config { name: String }
                2 | fn Main(config?: Config = Config{...base, name: "x"}) -> Html {
                  |                           ^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_parameter_with_fallback_non_literal_nested_in_literal() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(names?: Array[String] = ["a", other]) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                warning: Unused variable names
                  --> main.hop (line 1, col 9)
                1 | fn Main(names?: Array[String] = ["a", other]) -> Html {
                  |         ^^^^^

                error: Fallback values must be constant
                  --> main.hop (line 1, col 33)
                1 | fn Main(names?: Array[String] = ["a", other]) -> Html {
                  |                                 ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_optional_params_are_unused() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Config(debug?: Bool = false, timeout?: Int = 30) -> Html {<></>}
                fn Main() -> Html {
                  <Config />
                }
            "#},
            expect![[r#"
                warning: Unused variable debug
                  --> main.hop (line 1, col 11)
                1 | fn Config(debug?: Bool = false, timeout?: Int = 30) -> Html {<></>}
                  |           ^^^^^

                warning: Unused variable timeout
                  --> main.hop (line 1, col 33)
                1 | fn Config(debug?: Bool = false, timeout?: Int = 30) -> Html {<></>}
                  |                                 ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_empty_array_fallback_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn ItemList(items?: Array[String] = []) -> Html {
                  for item in items {
                    <>{item}</>
                  }
                }
                fn Main() -> Html {
                  <ItemList />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn ItemList(items: Array[String]) -> Html {
                  for item in items {
                    concat(
                      escape(item),
                    )
                  }
                }

                fn Main() -> Html {
                  ItemList(items: [])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_empty_fragment_fallback_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(children?: Html = <></>) -> Html {
                  <div>
                    {children}
                  </div>
                }
                fn Main() -> Html {
                  <Card />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  Card(children: concat())
                }
            "#]],
        );
    }

    #[test]
    fn rejects_non_empty_fragment_fallback_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children?: Html = <div></div>) -> Html {
                  <div>
                    {children}
                  </div>
                }
            "#},
            expect![[r#"
                error: Fallback values must be constant
                  --> main.hop (line 1, col 27)
                1 | fn Card(children?: Html = <div></div>) -> Html {
                  |                           ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_record_fallback_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Config { name: String, enabled: Bool }
                fn Settings(config?: Config = Config{name: "default", enabled: true}) -> Html {
                  <>
                    {config.name}
                  </>
                }
                fn Main() -> Html {
                  <Settings />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  Settings(config: Config {name: "default", enabled: true})
                }

                fn Settings(config: Config) -> Html {
                  concat(
                    escape(config.name),
                  )
                }

                -- type registry --
                record Config {
                  name: String,
                  enabled: Bool,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_enum_fallback_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Status { Active{since: Int}, Inactive, Pending }
                fn Badge(status?: Status = Status::Active{since: 2000}) -> Html {
                  <>
                    {match status {
                      Status::Active{since: _} => "active",
                      _ => "not active",
                    }}
                  </>
                }
                fn Main() -> Html {
                  <Badge />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Badge(status: Status) -> Html {
                  concat(
                    escape(match status {
                      Status::Active {since: _} => "active",
                      _ => "not active",
                    }),
                  )
                }

                fn Main() -> Html {
                  Badge(status: Status::Active {since: 2000})
                }

                -- type registry --
                enum Status {
                  Active {since: Int},
                  Inactive,
                  Pending,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_option_parameter_with_some_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match name.is_none() {true => <></>, false => <></>,}
                }
                fn Main() -> Html {
                  <Greeting name={Some("World")} />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match Option::is_none[String](self: name) {
                    true => concat(),
                    false => concat(),
                  }
                }

                fn Main() -> Html {
                  Greeting(name: Some("World"))
                }
            "#]],
        );
    }

    #[test]
    fn accepts_option_parameter_with_none_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match name.is_none() {true => <></>, false => <></>,}
                }
                fn Main() -> Html {
                  <Greeting name={None} />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match Option::is_none[String](self: name) {
                    true => concat(),
                    false => concat(),
                  }
                }

                fn Main() -> Html {
                  Greeting(name: None)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_option_parameter_with_fallback_none() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name?: Option[String] = None) -> Html {
                  match name.is_none() {true => <></>, false => <></>,}
                }
                fn Main() -> Html {
                  <Greeting />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match Option::is_none[String](self: name) {
                    true => concat(),
                    false => concat(),
                  }
                }

                fn Main() -> Html {
                  Greeting(name: None)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_option_parameter_with_fallback_some() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name?: Option[String] = Some("World")) -> Html {
                  match name.is_none() {true => <></>, false => <></>,}
                }
                fn Main() -> Html {
                  <Greeting />
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match Option::is_none[String](self: name) {
                    true => concat(),
                    false => concat(),
                  }
                }

                fn Main() -> Html {
                  Greeting(name: Some("World"))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_non_option_argument_for_option_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name: Option[String]) -> Html {
                  match name.is_none() {true => <></>, false => <></>,}
                }
                fn Main() -> Html {
                  <Greeting name="World" />
                }
            "#},
            expect![[r#"
                error: Expected Option[String] got String
                  --> main.hop (line 5, col 18)
                4 | fn Main() -> Html {
                5 |   <Greeting name="World" />
                  |                  ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_option() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(y) => <>found {y}</>,
                        None => <>nothing</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                  match x {
                    Some(y) => concat(
                      text("found "),
                      escape(y),
                    ),
                    None => concat(
                      text("nothing"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_enum() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Color { Red, Green, Blue }
                fn Main(c: Color) -> Html {
                    match c {
                        Color::Red => <>red</>,
                        Color::Green => <>green</>,
                        Color::Blue => <>blue</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(c: Color) -> Html {
                  match c {
                    Color::Red => concat(
                      text("red"),
                    ),
                    Color::Green => concat(
                      text("green"),
                    ),
                    Color::Blue => concat(
                      text("blue"),
                    ),
                  }
                }

                -- type registry --
                enum Color {
                  Red,
                  Green,
                  Blue,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_on_enum_expression_with_fields() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Status { Active{name: String}, Inactive }
                fn Main() -> Html {
                    match (Status::Active{name: "test"}) {
                        Status::Active{name: n} => <>{n}</>,
                        Status::Inactive => <>none</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  match Status::Active {name: "test"} {
                    Status::Active {name: n} => concat(
                      escape(n),
                    ),
                    Status::Inactive => concat(
                      text("none"),
                    ),
                  }
                }

                -- type registry --
                enum Status {
                  Active {name: String},
                  Inactive,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_bool() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(flag: Bool) -> Html {
                    match flag {
                        true => <>yes</>,
                        false => <>no</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(flag: Bool) -> Html {
                  match flag {
                    true => concat(
                      text("yes"),
                    ),
                    false => concat(
                      text("no"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_none_in_first_arm_given_return_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn f(b: Bool) -> Option[Int] {
                  match b { true => None, false => Some(1) }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn f(b: Bool) -> Option[Int] {
                  match b {
                    true => None,
                    false => Some(1),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_none_in_every_arm_given_return_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn f(b: Bool) -> Option[Int] {
                  match b { true => None, false => None }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn f(b: Bool) -> Option[Int] {
                  match b {
                    true => None,
                    false => None,
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_pattern_type_mismatch() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(flag: Bool) -> Html {
                    match flag {
                        Some(x) => <>yes</>,
                    }
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Bool
                  --> main.hop (line 3, col 9)
                2 |     match flag {
                3 |         Some(x) => <>yes</>,
                  |         ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_binding_in_match_arm_children() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(name) => <div class={name}></div>,
                        None => <>nothing</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                  match x {
                    Some(name) => element(
                      tag: "div",
                      attrs: [
                        class: escape(name),
                      ],
                      children: concat(),
                    ),
                    None => concat(
                      text("nothing"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_missing_option_arm() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(y) => <>{y}</>,
                    }
                }
            "#},
            expect![[r#"
                error: Missing pattern(s) None
                  --> main.hop (line 2, col 11)
                1 | fn Main(x: Option[String]) -> Html {
                2 |     match x {
                  |           ^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_missing_bool_arm() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(flag: Bool) -> Html {
                    match flag {
                        true => <>yes</>,
                    }
                }
            "#},
            expect![[r#"
                error: Missing pattern(s) false
                  --> main.hop (line 2, col 11)
                1 | fn Main(flag: Bool) -> Html {
                2 |     match flag {
                  |           ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_on_unused_binding_in_match_arm() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(unused) => <>found something</>,
                        None => <>nothing</>,
                    }
                }
            "#},
            expect![[r#"
                warning: Unused variable unused
                  --> main.hop (line 3, col 14)
                2 |     match x {
                3 |         Some(unused) => <>found something</>,
                  |              ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_binding_that_shadows_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(x) => <>{x}</>,
                        None => <>nothing</>,
                    }
                }
            "#},
            expect![[r#"
                error: Variable x is already defined
                  --> main.hop (line 3, col 14)
                2 |     match x {
                3 |         Some(x) => <>{x}</>,
                  |              ^

                error: Expected String or Html got Option[String]
                  --> main.hop (line 3, col 23)
                2 |     match x {
                3 |         Some(x) => <>{x}</>,
                  |                       ^
            "#]],
        );
    }

    #[test]
    fn rejects_a_bad_pattern_and_still_typechecks_other_arms() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(unused) => <>{missing}</>,
                        Colour::Red => <>red</>,
                        None => <>nothing</>,
                    }
                }
            "#},
            expect![[r#"
                warning: Unused variable unused
                  --> main.hop (line 3, col 14)
                2 |     match x {
                3 |         Some(unused) => <>{missing}</>,
                  |              ^^^^^^

                error: Undefined variable: missing
                  --> main.hop (line 3, col 28)
                2 |     match x {
                3 |         Some(unused) => <>{missing}</>,
                  |                            ^^^^^^^

                error: Type 'Colour' is not defined
                  --> main.hop (line 4, col 9)
                3 |         Some(unused) => <>{missing}</>,
                4 |         Colour::Red => <>red</>,
                  |         ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_shorthand_binding_that_shadows_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Event { Comment {author: String} }
                fn Main(author: String, event: Event) -> Html {
                    match event {
                        Event::Comment {author} => <>{author}</>,
                    }
                }
            "#},
            expect![[r#"
                error: Variable author is already defined
                  --> main.hop (line 4, col 25)
                3 |     match event {
                4 |         Event::Comment {author} => <>{author}</>,
                  |                         ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_only_wildcard() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Color { Red, Green, Blue }
                fn Main(c: Color) -> Html {
                    match c {
                        _ => <>any color</>,
                    }
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                  --> main.hop (line 3, col 11)
                2 | fn Main(c: Color) -> Html {
                3 |     match c {
                  |           ^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_nested_wildcard_record_followed_by_wildcard() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Role { title: String, salary: Int }
                record User { role: Role, created_at: Int }
                fn Main(user: User) -> Html {
                    match user {
                        User{role: Role{title: _, salary: _}, created_at: _} => <>matched</>,
                        _ => <>fallback</>,
                    }
                }
            "#},
            expect![[r#"
                error: Unreachable pattern _
                  --> main.hop (line 6, col 9)
                5 |         User{role: Role{title: _, salary: _}, created_at: _} => <>matched</>,
                6 |         _ => <>fallback</>,
                  |         ^
            "#]],
        );
    }

    #[test]
    fn rejects_match_with_nested_wildcard_record() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Role { title: String, salary: Int }
                record User { role: Role, created_at: Int }
                fn Main(user: User) -> Html {
                    match user {
                        User{role: Role{title: _, salary: _}, created_at: _} => <>matched</>,
                    }
                }
            "#},
            expect![[r#"
                error: Useless match expression: does not branch or bind any variables
                  --> main.hop (line 4, col 11)
                3 | fn Main(user: User) -> Html {
                4 |     match user {
                  |           ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_nested_match_expressions() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[Option[String]]) -> Html {
                    match x {
                        Some(inner) => {
                          match inner {
                              Some(s) => <>{s}</>,
                              None => <>inner none</>,
                          }
                        },
                        None => <>outer none</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(x: Option[Option[String]]) -> Html {
                  match x {
                    Some(inner) => match inner {
                      Some(s) => concat(
                        escape(s),
                      ),
                      None => concat(
                        text("inner none"),
                      ),
                    },
                    None => concat(
                      text("outer none"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_inside_for_loop() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[Option[String]]) -> Html {
                    for item in items {
                        match item {
                            Some(s) => <>{s}</>,
                            None => <>-</>,
                        }
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(items: Array[Option[String]]) -> Html {
                  for item in items {
                    match item {
                      Some(s) => concat(
                        escape(s),
                      ),
                      None => concat(
                        text("-"),
                      ),
                    }
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_over_array() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  for item in items {
                    <li>{item}</li>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  for item in items {
                    element(
                      tag: "li",
                      attrs: [],
                      children: concat(
                        escape(item),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_over_inclusive_range() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(n: Int) -> Html {
                  for i in 1..=n {
                    <span>{i.to_string()}</span>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(n: Int) -> Html {
                  for i in range_inclusive(1, n) {
                    element(
                      tag: "span",
                      attrs: [],
                      children: concat(
                        escape(i.to_string()),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_with_discarded_variable() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(n: Int) -> Html {
                  for _ in 1..=n {
                    <span>.</span>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(n: Int) -> Html {
                  for _ in range_inclusive(1, n) {
                    element(
                      tag: "span",
                      attrs: [],
                      children: concat(
                        text("."),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_with_let_in_body() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  name: String
                }
                fn Main(items: Array[Item]) -> Html {
                  for item in items {
                    let name = item.name;
                    <li>{name}</li>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(items: Array[Item]) -> Html {
                  for item in items {
                    let name = item.name in element(
                      tag: "li",
                      attrs: [],
                      children: concat(
                        escape(name),
                      ),
                    )
                  }
                }

                -- type registry --
                record Item {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_name_used_inside_for_expression_body() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  name: String
                }
                fn Main(n: Int) -> Html {
                  for _ in 1..=n {
                    <li>{Item {name: "x"}.name}</li>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(n: Int) -> Html {
                  for _ in range_inclusive(1, n) {
                    element(
                      tag: "li",
                      attrs: [],
                      children: concat(
                        escape(Item {name: "x"}.name),
                      ),
                    )
                  }
                }

                -- type registry --
                record Item {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_over_non_array() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(flag: Bool) -> Html {
                  for item in flag {
                    <li>{item}</li>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Array[...] got Bool
                  --> main.hop (line 2, col 15)
                1 | fn Main(flag: Bool) -> Html {
                2 |   for item in flag {
                  |               ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_with_non_int_range_bound() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(limit: String) -> Html {
                  for i in 1..=limit {
                    <span>{i.to_string()}</span>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 2, col 16)
                1 | fn Main(limit: String) -> Html {
                2 |   for i in 1..=limit {
                  |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_with_non_html_body() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  <div>{for item in items { item }}</div>
                }
            "#},
            expect![[r#"
                error: Expected Html got String
                  --> main.hop (line 2, col 29)
                1 | fn Main(items: Array[String]) -> Html {
                2 |   <div>{for item in items { item }}</div>
                  |                             ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_shadowing_an_existing_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(item: String, items: Array[String]) -> Html {
                  <div>{item}{for item in items { <li>{item}</li> }}</div>
                }
            "#},
            expect![[r#"
                error: Variable item is already defined
                  --> main.hop (line 2, col 19)
                1 | fn Main(item: String, items: Array[String]) -> Html {
                2 |   <div>{item}{for item in items { <li>{item}</li> }}</div>
                  |                   ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_for_expression_with_unused_loop_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[String]) -> Html {
                  for item in items {
                    <li>x</li>
                  }
                }
            "#},
            expect![[r#"
                warning: Unused variable item
                  --> main.hop (line 2, col 7)
                1 | fn Main(items: Array[String]) -> Html {
                2 |   for item in items {
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_for_expression_with_tuple_and_record_patterns() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item { label: String, count: Int }
                fn Main(pairs: Array[Tuple[String, Int]], items: Array[Item]) -> Html {
                  <ul>
                    {for (a, _) in pairs key a { <li>{a}</li> }}
                    {for Item {label: b, count} in items { <li>{b}{count.to_string()}</li> }}
                    {for (_, _) in pairs { <li>x</li> }}
                  </ul>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(pairs: Array[Tuple[String, Int]], items: Array[Item]) -> Html {
                  element(
                    tag: "ul",
                    attrs: [],
                    children: concat(
                      for (a, _) in pairs key a {
                        element(
                          tag: "li",
                          attrs: [],
                          children: concat(
                            escape(a),
                          ),
                        )
                      },
                      for Item {label: b, count: count} in items {
                        element(
                          tag: "li",
                          attrs: [],
                          children: concat(
                            escape(b),
                            escape(count.to_string()),
                          ),
                        )
                      },
                      for (_, _) in pairs {
                        element(
                          tag: "li",
                          attrs: [],
                          children: concat(
                            text("x"),
                          ),
                        )
                      },
                    ),
                  )
                }

                -- type registry --
                record Item {
                  label: String,
                  count: Int,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_for_pattern_that_does_not_match_every_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[Option[String]]) -> Html {
                  for Some(a) in items { <li>{a}</li> }
                }
                fn Flags(items: Array[Tuple[Bool, Int]]) -> Html {
                  for (true, a) in items { <li>{a.to_string()}</li> }
                }
            "#},
            expect![[r#"
                error: A for pattern must match every value
                  --> main.hop (line 2, col 7)
                1 | fn Main(items: Array[Option[String]]) -> Html {
                2 |   for Some(a) in items { <li>{a}</li> }
                  |       ^^^^^^^

                error: A for pattern must match every value
                  --> main.hop (line 5, col 8)
                4 | fn Flags(items: Array[Tuple[Bool, Int]]) -> Html {
                5 |   for (true, a) in items { <li>{a.to_string()}</li> }
                  |        ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_for_pattern_of_another_type_than_the_elements() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item { label: String }
                fn Main(items: Array[String]) -> Html {
                  for (a, b) in items { <li>{a}{b}</li> }
                }
                fn Labels(items: Array[Tuple[Int, Int]]) -> Html {
                  for Item {label} in items { <li>{label}</li> }
                }
            "#},
            expect![[r#"
                error: Pattern does not match type String
                  --> main.hop (line 3, col 7)
                2 | fn Main(items: Array[String]) -> Html {
                3 |   for (a, b) in items { <li>{a}{b}</li> }
                  |       ^^^^^^

                error: Pattern does not match type Tuple[Int, Int]
                  --> main.hop (line 6, col 7)
                5 | fn Labels(items: Array[Tuple[Int, Int]]) -> Html {
                6 |   for Item {label} in items { <li>{label}</li> }
                  |       ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_for_pattern_that_binds_a_name_twice_or_does_not_use_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[Tuple[String, String]]) -> Html {
                  for (a, a) in items { <li>{a}</li> }
                }
                fn Pairs(items: Array[Tuple[String, String]]) -> Html {
                  for (a, b) in items { <li>{a}</li> }
                }
                fn Shadow(a: String, items: Array[Tuple[String, String]]) -> Html {
                  <div>{a}{for (a, b) in items { <li>{a}{b}</li> }}</div>
                }
            "#},
            expect![[r#"
                error: Variable a is bound more than once in the pattern
                  --> main.hop (line 2, col 11)
                1 | fn Main(items: Array[Tuple[String, String]]) -> Html {
                2 |   for (a, a) in items { <li>{a}</li> }
                  |           ^

                warning: Unused variable b
                  --> main.hop (line 5, col 11)
                4 | fn Pairs(items: Array[Tuple[String, String]]) -> Html {
                5 |   for (a, b) in items { <li>{a}</li> }
                  |           ^

                error: Variable a is already defined
                  --> main.hop (line 8, col 17)
                7 | fn Shadow(a: String, items: Array[Tuple[String, String]]) -> Html {
                8 |   <div>{a}{for (a, b) in items { <li>{a}{b}</li> }}</div>
                  |                 ^
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_wildcard_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    match x {
                        Some(_) => <>found something</>,
                        None => <>nothing</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                  match x {
                    Some(_) => concat(
                      text("found something"),
                    ),
                    None => concat(
                      text("nothing"),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_multiple_bindings_with_same_name_in_different_arms() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(r1: Option[String], r2: Option[Bool]) -> Html {
                    match r1 {
                        Some(bound) => <>{bound}</>,
                        None => {
                          match r2 {
                              Some(bound) => {
                                {match bound {
                                  true => <>yes</>,
                                  false => <></>,
                                }}
                              },
                              None => <>both none</>,
                          }
                        },
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(r1: Option[String], r2: Option[Bool]) -> Html {
                  match r1 {
                    Some(bound) => concat(
                      escape(bound),
                    ),
                    None => match r2 {
                      Some(bound) => match bound {
                        true => concat(
                          text("yes"),
                        ),
                        false => concat(),
                      },
                      None => concat(
                        text("both none"),
                      ),
                    },
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_with_record_field_subject() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User { name: Option[String] }
                fn Main(user: User) -> Html {
                    match user.name {
                        Some(n) => <>{n}</>,
                        None => <>anonymous</>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  match user.name {
                    Some(n) => concat(
                      escape(n),
                    ),
                    None => concat(
                      text("anonymous"),
                    ),
                  }
                }

                -- type registry --
                record User {
                  name: Option[String],
                }
            "#]],
        );
    }

    #[test]
    fn rejects_option_pattern_on_int() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(count: Int) -> Html {
                    match count {
                        Some(x) => <>{x}</>,
                    }
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Int
                  --> main.hop (line 3, col 9)
                2 |     match count {
                3 |         Some(x) => <>{x}</>,
                  |         ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_match_inside_bool_match() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(show: Bool, x: Option[String]) -> Html {
                    match show {
                      true => {match x {
                          Some(v) => <>{v}</>,
                          None => <>none</>,
                      }},
                      false => <></>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(show: Bool, x: Option[String]) -> Html {
                  match show {
                    true => match x {
                      Some(v) => concat(
                        escape(v),
                      ),
                      None => concat(
                        text("none"),
                      ),
                    },
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_match_in_html_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                    <div>
                        {match x {
                            Some(v) => <span>{v}</span>,
                            None => <span>none</span>,
                        }}
                    </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(x: Option[String]) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      match x {
                        Some(v) => element(
                          tag: "span",
                          attrs: [],
                          children: concat(
                            escape(v),
                          ),
                        ),
                        None => element(
                          tag: "span",
                          attrs: [],
                          children: concat(
                            text("none"),
                          ),
                        ),
                      },
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_shadowed_variable_in_nested_match_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(c: Option[String]) -> Html {
                  match c {
                    Some(x) => {
                      <>
                        {match Some("foo") {
                          None    => x,
                          Some(x) => x,
                        }}
                      </>
                    },
                    None => <></>,
                  }
                }
            "#},
            expect![[r#"
                error: Variable x is already defined
                  --> main.hop (line 7, col 16)
                 6 |           None    => x,
                 7 |           Some(x) => x,
                   |                ^
            "#]],
        );
    }

    #[test]
    fn accepts_bool_values_for_boolean_attributes() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(is_required: Bool) -> Html {
                  <input required={is_required} disabled={true} readonly={false}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(is_required: Bool) -> Html {
                  element(
                    tag: "input",
                    attrs: [
                      required: is_required,
                      disabled: true,
                      readonly: false,
                    ],
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_string_for_boolean_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(kind: String) -> Html {
                  <div>
                    <input required="true"/>
                    <input required={kind}/>
                    <input required={1}/>
                  </div>
                }
            "#},
            expect![[r#"
                error: Expected Bool got String
                  --> main.hop (line 3, col 21)
                2 |   <div>
                3 |     <input required="true"/>
                  |                     ^^^^^^

                error: Expected Bool got String
                  --> main.hop (line 4, col 22)
                3 |     <input required="true"/>
                4 |     <input required={kind}/>
                  |                      ^^^^

                error: Expected Bool got Int
                  --> main.hop (line 5, col 22)
                4 |     <input required={kind}/>
                5 |     <input required={1}/>
                  |                      ^
            "#]],
        );
    }

    #[test]
    fn rejects_bool_for_string_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(active: Bool) -> Html {
                  <div>
                    <div hidden={true}></div>
                    <div data-active={active}></div>
                  </div>
                }
            "#},
            expect![[r#"
                error: Expected String got Bool
                  --> main.hop (line 3, col 18)
                2 |   <div>
                3 |     <div hidden={true}></div>
                  |                  ^^^^

                error: Expected String got Bool
                  --> main.hop (line 4, col 23)
                3 |     <div hidden={true}></div>
                4 |     <div data-active={active}></div>
                  |                       ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_bool_for_boolean_attribute_forwarded_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest>
                    Save
                  </button>
                }

                fn Main(busy: Bool) -> Html {
                  <div>
                    <Button disabled={busy}/>
                    {Button(disabled: true)}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Button(...rest) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      text("Save"),
                    ),
                  )
                }

                fn Main(busy: Bool) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Button(rest: [
                        disabled: busy,
                      ]),
                      Button(rest: [
                        disabled: true,
                      ]),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_string_for_boolean_attribute_forwarded_through_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest>
                    Save
                  </button>
                }

                fn Main() -> Html {
                  <div>
                    <Button disabled="true"/>
                    {Button(disabled: "true")}
                  </div>
                }
            "#},
            expect![[r#"
                error: Expected Bool got String
                  --> main.hop (line 9, col 22)
                 8 |   <div>
                 9 |     <Button disabled="true"/>
                   |                      ^^^^^^

                error: Expected Bool got String
                  --> main.hop (line 10, col 23)
                 9 |     <Button disabled="true"/>
                10 |     {Button(disabled: "true")}
                   |                       ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_option_string_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(maybe: Option[String]) -> Html {
                  <div data-x={maybe}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Option[String]
                  --> main.hop (line 2, col 16)
                1 | fn Main(maybe: Option[String]) -> Html {
                2 |   <div data-x={maybe}></div>
                  |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_some_as_attribute_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <div data-x={Some("hello")}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Option[String]
                  --> main.hop (line 2, col 16)
                1 | fn Main() -> Html {
                2 |   <div data-x={Some("hello")}></div>
                  |                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_option_non_string_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(maybe: Option[Int]) -> Html {
                  <div data-x={maybe}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Option[Int]
                  --> main.hop (line 2, col 16)
                1 | fn Main(maybe: Option[Int]) -> Html {
                2 |   <div data-x={maybe}></div>
                  |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_option_bool_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(maybe: Option[Bool]) -> Html {
                  <div data-x={maybe}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Option[Bool]
                  --> main.hop (line 2, col 16)
                1 | fn Main(maybe: Option[Bool]) -> Html {
                2 |   <div data-x={maybe}></div>
                  |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_nested_option_string_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(maybe: Option[Option[String]]) -> Html {
                  <div data-x={maybe}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Option[Option[String]]
                  --> main.hop (line 2, col 16)
                1 | fn Main(maybe: Option[Option[String]]) -> Html {
                2 |   <div data-x={maybe}></div>
                  |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_non_string_attribute_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(count: Int) -> Html {
                  <div data-count={count}></div>
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 2, col 20)
                1 | fn Main(count: Int) -> Html {
                2 |   <div data-count={count}></div>
                  |                    ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_event_handler_attributes() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <button onclick="alert(1)">Click</button>
                }
            "#},
            expect![[r#"
                error: <button> does not accept attribute 'onclick'
                  --> main.hop (line 2, col 11)
                1 | fn Main() -> Html {
                2 |   <button onclick="alert(1)">Click</button>
                  |           ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_event_handler_attributes_case_insensitively() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <>
                    <button onClick="alert(1)">Click</button>
                    <button ONCLICK="alert(1)">Click</button>
                  </>
                }
            "#},
            expect![[r#"
                error: <button> does not accept attribute 'onClick'
                  --> main.hop (line 3, col 13)
                2 |   <>
                3 |     <button onClick="alert(1)">Click</button>
                  |             ^^^^^^^

                error: <button> does not accept attribute 'ONCLICK'
                  --> main.hop (line 4, col 13)
                3 |     <button onClick="alert(1)">Click</button>
                4 |     <button ONCLICK="alert(1)">Click</button>
                  |             ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_html_attribute() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <div flooble="x"></div>
                }
            "#},
            expect![[r#"
                error: <div> does not accept attribute 'flooble'
                  --> main.hop (line 2, col 8)
                1 | fn Main() -> Html {
                2 |   <div flooble="x"></div>
                  |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_event_handler_attributes_on_svg() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <svg onload="alert(1)"></svg>
                }
            "#},
            expect![[r#"
                error: <svg> does not accept attribute 'onload'
                  --> main.hop (line 2, col 8)
                1 | fn Main() -> Html {
                2 |   <svg onload="alert(1)"></svg>
                  |        ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_forwarded_event_handler_attribute_on_svg_root_element() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Icon(...rest: Omit[HtmlSvgParams, "children"]) -> Html {
                  <svg ...rest></svg>
                }

                fn Main() -> Html {
                  <Icon onclick="alert(1)"/>
                }
            "#},
            expect![[r#"
                error: Function Icon does not accept argument 'onclick'
                  --> main.hop (line 6, col 9)
                5 | fn Main() -> Html {
                6 |   <Icon onclick="alert(1)"/>
                  |         ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_attribute_on_wrong_element() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <button href="/"></button>
                }
            "#},
            expect![[r#"
                error: <button> does not accept attribute 'href'
                  --> main.hop (line 2, col 11)
                1 | fn Main() -> Html {
                2 |   <button href="/"></button>
                  |           ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_http_equiv_attribute_on_meta() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(url: String) -> Html {
                  <meta http-equiv="refresh" content={url}/>
                }
            "#},
            expect![[r#"
                error: <meta> does not accept attribute 'http-equiv'
                  --> main.hop (line 2, col 9)
                1 | fn Main(url: String) -> Html {
                2 |   <meta http-equiv="refresh" content={url}/>
                  |         ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_attribute_on_correct_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <a href="/">link</a>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "a",
                    attrs: [
                      href: escape("/"),
                    ],
                    children: concat(
                      text("link"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_forwarded_attribute_invalid_on_function_root_element() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Btn(children: Html, ...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest>{children}</button>
                }

                fn Main() -> Html {
                  <Btn href="/">click</Btn>
                }
            "#},
            expect![[r#"
                error: Function Btn does not accept argument 'href'
                  --> main.hop (line 6, col 8)
                5 | fn Main() -> Html {
                6 |   <Btn href="/">click</Btn>
                  |        ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_forwarded_attribute_valid_on_function_root_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Btn(children: Html, ...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest>{children}</button>
                }

                fn Main() -> Html {
                  <Btn disabled={true}>click</Btn>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Btn(children: Html, ...rest) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Main() -> Html {
                  Btn(children: concat(
                    text("click"),
                  ), rest: [
                    disabled: true,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_data_and_aria_attributes() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <div data-x="1" aria-label="hello"></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      data-x: escape("1"),
                      aria-label: escape("hello"),
                    ],
                    children: concat(),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_svg_attributes_without_name_validation() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <svg viewBox="0 0 10 10"><path d="M0 0 L10 10"></path></svg>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "svg",
                    attrs: [
                      viewBox: escape("0 0 10 10"),
                    ],
                    children: concat(
                      element(
                        tag: "path",
                        attrs: [
                          d: escape("M0 0 L10 10"),
                        ],
                        children: concat(),
                      ),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unused_children_named_param_with_non_fragment_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Separator(children?: String = "") -> Html {
                  <li>separator</li>
                }
                fn Main() -> Html {
                  <Separator />
                }
            "#},
            expect![[r#"
                warning: Unused variable children
                  --> main.hop (line 1, col 14)
                1 | fn Separator(children?: String = "") -> Html {
                  |              ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_let_binding_used_in_markup() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name: String = "World";
                  <div>Hello {name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let name = "World" in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      text("Hello "),
                      escape(name),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_inferred_string_let_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name = "World";
                  <div>{name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let name = "World" in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(name),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_inferred_int_let_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let count = 42;
                  <div>{count.to_string()}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let count = 42 in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(count.to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_inferred_float_let_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let price = 2.5;
                  <div>{price.to_int().to_string()}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let price = 2.5 in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(price.to_int().to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_inferred_nonempty_array_let_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let items = [1, 2, 3];
                  <div>{items.len().to_string()}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let items = [1, 2, 3] in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(items.len().to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_inferred_record_expression_let_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User { name: String, age: Int }
                fn Main() -> Html {
                  let user = User {name: "Alice", age: 30};
                  <div>{user.name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let user = User {name: "Alice", age: 30} in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(user.name),
                    ),
                  )
                }

                -- type registry --
                record User {
                  name: String,
                  age: Int,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_spread_of_variable() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User { name: String, age: Int }
                fn Main(user: User) -> Html {
                  let updated = User {...user, name: "Jane"};
                  <div>{updated.name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  let updated = User {...user, name: "Jane"} in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(updated.name),
                    ),
                  )
                }

                -- type registry --
                record User {
                  name: String,
                  age: Int,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_spread_of_expression() {
        accept(
            indoc! {r#"
                -- main.hop --
                record State { query: String, num: Int }
                record App { inner: State }
                fn Main(app: App) -> Html {
                  let next = State {...app.inner, num: 1};
                  <div>{next.query}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(app: App) -> Html {
                  let next = State {...app.inner, num: 1} in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(next.query),
                    ),
                  )
                }

                -- type registry --
                record App {
                  inner: State,
                }

                record State {
                  query: String,
                  num: Int,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_spread_with_all_fields_overridden() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User { name: String, age: Int }
                fn Main(user: User) -> Html {
                  let updated = User {...user, name: "Jane", age: 30};
                  <div>{updated.name}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(user: User) -> Html {
                  let updated = User {...user, name: "Jane", age: 30} in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(updated.name),
                    ),
                  )
                }

                -- type registry --
                record User {
                  name: String,
                  age: Int,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_spread_of_different_record_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                record User { name: String }
                record Admin { name: String }
                fn Main(admin: Admin) -> Html {
                  let user = User {...admin};
                  <div>{user.name}</div>
                }
            "#},
            expect![[r#"
                error: Expected User got Admin
                  --> main.hop (line 4, col 23)
                3 | fn Main(admin: Admin) -> Html {
                4 |   let user = User {...admin};
                  |                       ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_record_with_shorthand_fields() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item { id: Int, label: String }
                fn Main(id: Int, label: String) -> Html {
                  let item = Item {id, label};
                  <div>{item.label}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(id: Int, label: String) -> Html {
                  let item = Item {id: id, label: label} in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(item.label),
                    ),
                  )
                }

                -- type registry --
                record Item {
                  id: Int,
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_shorthand_field_without_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item { id: Int, label: String }
                fn Main(id: Int) -> Html {
                  let item = Item {id, label};
                  <div>{item.label}</div>
                }
            "#},
            expect![[r#"
                error: Undefined variable: label
                  --> main.hop (line 3, col 24)
                2 | fn Main(id: Int) -> Html {
                3 |   let item = Item {id, label};
                  |                        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_shorthand_field_with_variable_of_wrong_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item { id: Int, label: String }
                fn Main(id: String, label: String) -> Html {
                  let item = Item {id, label};
                  <div>{item.label}</div>
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 3, col 20)
                2 | fn Main(id: String, label: String) -> Html {
                3 |   let item = Item {id, label};
                  |                    ^^
            "#]],
        );
    }

    #[test]
    fn accepts_enum_variant_with_shorthand_fields() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Event { Click {x: Int, y: Int} }
                fn Main(x: Int, y: Int) -> Html {
                  let e = Event::Click {x, y};
                  <div>{match e { Event::Click {x: a, y: b} => (a + b).to_string() }}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(x: Int, y: Int) -> Html {
                  let e = Event::Click {x: x, y: y} in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(match e {
                        Event::Click {x: a, y: b} => add(a, b).to_string(),
                      }),
                    ),
                  )
                }

                -- type registry --
                enum Event {
                  Click {x: Int, y: Int},
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mixed_annotated_and_inferred_bindings() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let first: String = "Hello";
                  let second = "World";
                  <div>{first}{second}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let first = "Hello" in let second = "World" in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(first),
                      escape(second),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_binding_referencing_earlier_inferred_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let greeting = "Hello";
                  let shout = greeting;
                  <div>{shout}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let greeting = "Hello" in let shout = greeting in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(shout),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unused_inferred_let_binding() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name = "World";
                  <div>x</div>
                }
            "#},
            expect![[r#"
                warning: Unused variable name
                  --> main.hop (line 2, col 7)
                1 | fn Main() -> Html {
                2 |   let name = "World";
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_inferring_empty_array_let_binding() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let items = [];
                  <div>x</div>
                }
            "#},
            expect![[r#"
                error: Cannot infer type of []
                  --> main.hop (line 2, col 15)
                1 | fn Main() -> Html {
                2 |   let items = [];
                  |               ^^
            "#]],
        );
    }

    #[test]
    fn rejects_inferring_none_let_binding() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let maybe = None;
                  <div>x</div>
                }
            "#},
            expect![[r#"
                error: Cannot infer type of None
                  --> main.hop (line 2, col 15)
                1 | fn Main() -> Html {
                2 |   let maybe = None;
                  |               ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_on_let_with_unused_variable() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name: String = "World";
                  <div>Hello</div>
                }
            "#},
            expect![[r#"
                warning: Unused variable name
                  --> main.hop (line 2, col 7)
                1 | fn Main() -> Html {
                2 |   let name: String = "World";
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_let_shadowing_another_let() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name: String = "First";
                  let name: String = "Second";
                  <div>{name}</div>
                }
            "#},
            expect![[r#"
                error: Variable name is already defined
                  --> main.hop (line 3, col 7)
                2 |   let name: String = "First";
                3 |   let name: String = "Second";
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_let_with_same_name_in_sibling_scope() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <>
                    {
                      let name: String = "First";
                      <div>{name}</div>
                    }
                    {
                      let name: String = "Second";
                      <div>{name}</div>
                    }
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  concat(
                    let name = "First" in element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(name),
                      ),
                    ),
                    let name = "Second" in element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(name),
                      ),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_let_with_type_mismatch() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name: String = 42;
                  <div>{name}</div>
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 2, col 22)
                1 | fn Main() -> Html {
                2 |   let name: String = 42;
                  |                      ^^
            "#]],
        );
    }

    #[test]
    fn accepts_let_with_multiple_bindings() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let first: String = "Hello";
                  let second: String = "World";
                  <div>{first} {second}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let first = "Hello" in let second = "World" in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(first),
                      text(" "),
                      escape(second),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_let_with_duplicate_bindings() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name: String = "Hello";
                  let name: String = "World";
                  <div>{name}</div>
                }
            "#},
            expect![[r#"
                error: Variable name is already defined
                  --> main.hop (line 3, col 7)
                2 |   let name: String = "Hello";
                3 |   let name: String = "World";
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_let_with_unused_second_binding() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let name: String = "Hello";
                  let count: Int = 42;
                  <div>{name}</div>
                }
            "#},
            expect![[r#"
                warning: Unused variable count
                  --> main.hop (line 3, col 7)
                2 |   let name: String = "Hello";
                3 |   let count: Int = 42;
                  |       ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_later_binding_to_reference_earlier_binding() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let greeting: String = "Hello";
                  let message: String = greeting;
                  <div>{message}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let greeting = "Hello" in let message = greeting in element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(message),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_chained_bindings_with_arithmetic() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x: Int = 0;
                  let y: Int = x + 1;
                  let z: Int = y + 2;
                  match z == 3 {
                    true => <div>correct</div>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let x = 0 in let y = add(x, 1) in let z = add(y, 2) in match eq(z, 3) {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("correct"),
                      ),
                    ),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_binding_that_references_later_binding() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x: Int = y + 1;
                  let y: Int = 0;
                  match x == 1 {
                    true => <div>correct</div>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                error: Undefined variable: y
                  --> main.hop (line 2, col 16)
                1 | fn Main() -> Html {
                2 |   let x: Int = y + 1;
                  |                ^

                warning: Unused variable y
                  --> main.hop (line 3, col 7)
                2 |   let x: Int = y + 1;
                3 |   let y: Int = 0;
                  |       ^
            "#]],
        );
    }

    #[test]
    fn rejects_annotated_binding_that_references_itself() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x: Int = x;
                  <div>{x.to_string()}</div>
                }
            "#},
            expect![[r#"
                error: Undefined variable: x
                  --> main.hop (line 2, col 16)
                1 | fn Main() -> Html {
                2 |   let x: Int = x;
                  |                ^
            "#]],
        );
    }

    #[test]
    fn rejects_inferred_binding_that_references_itself() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x = x;
                  <div>{x.to_string()}</div>
                }
            "#},
            expect![[r#"
                error: Undefined variable: x
                  --> main.hop (line 2, col 11)
                1 | fn Main() -> Html {
                2 |   let x = x;
                  |           ^
            "#]],
        );
    }

    #[test]
    fn rejects_a_binding_with_a_bad_value_once_when_later_bindings_reference_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x: Int = missing;
                  let y: Int = x + 1;
                  <div>{y.to_string()}</div>
                }
            "#},
            expect![[r#"
                error: Undefined variable: missing
                  --> main.hop (line 2, col 16)
                1 | fn Main() -> Html {
                2 |   let x: Int = missing;
                  |                ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_page_without_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    <div>Hello</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Hello"),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_void_element_with_end_tag() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(name: String) -> Html {
                  <p>
                    <br></br>
                    <br>
                    </br>
                    <br><!-- comment --></br>
                    <br>text</br>
                    <img src="a.png">{name}</img>
                  </p>
                }
            "#},
            expect![[r#"
                warning: Unused variable name
                  --> main.hop (line 1, col 9)
                 1 | fn Main(name: String) -> Html {
                   |         ^^^^

                error: <br> is a void element and cannot have an end tag
                  --> main.hop (line 3, col 11)
                 2 |   <p>
                 3 |     <br></br>
                   |           ^^

                error: <br> is a void element and cannot have an end tag
                  --> main.hop (line 5, col 7)
                 4 |     <br>
                 5 |     </br>
                   |       ^^

                error: <br> is a void element and cannot have an end tag
                  --> main.hop (line 6, col 27)
                 5 |     </br>
                 6 |     <br><!-- comment --></br>
                   |                           ^^

                error: <br> is a void element and cannot have an end tag
                  --> main.hop (line 7, col 15)
                 6 |     <br><!-- comment --></br>
                 7 |     <br>text</br>
                   |               ^^

                error: <img> is a void element and cannot have an end tag
                  --> main.hop (line 8, col 30)
                 7 |     <br>text</br>
                 8 |     <img src="a.png">{name}</img>
                   |                              ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_iframe_with_end_tag() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(name: String) -> Html {
                  <p>
                    <iframe src="a.html"></iframe>
                    <iframe src="a.html">{name}</iframe>
                    <iframe src="a.html"/>
                  </p>
                }
            "#},
            expect![[r#"
                warning: Unused variable name
                  --> main.hop (line 1, col 9)
                1 | fn Main(name: String) -> Html {
                  |         ^^^^

                error: <iframe> does not accept attribute 'children'
                  --> main.hop (line 3, col 28)
                2 |   <p>
                3 |     <iframe src="a.html"></iframe>
                  |                            ^^^^^^

                error: <iframe> does not accept attribute 'children'
                  --> main.hop (line 4, col 26)
                3 |     <iframe src="a.html"></iframe>
                4 |     <iframe src="a.html">{name}</iframe>
                  |                          ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_title_with_end_tag() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(name: String) -> Html {
                  <p>
                    <title></title>
                    <title>{name}</title>
                    <title text={name}/>
                  </p>
                }
            "#},
            expect![[r#"
                error: <title> does not accept attribute 'children'
                  --> main.hop (line 3, col 14)
                2 |   <p>
                3 |     <title></title>
                  |              ^^^^^

                error: <title> does not accept attribute 'children'
                  --> main.hop (line 4, col 12)
                3 |     <title></title>
                4 |     <title>{name}</title>
                  |            ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_children_in_the_row_of_a_title() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Title(...rest: Omit[HtmlTitleParams, "children"]) -> Html {
                  <title ...rest/>
                }
            "#},
            expect![[r#"
                error: HtmlTitleParams has no parameter 'children'
                  --> main.hop (line 1, col 41)
                1 | fn Title(...rest: Omit[HtmlTitleParams, "children"]) -> Html {
                  |                                         ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_textarea_with_end_tag() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(name: String) -> Html {
                  <p>
                    <textarea></textarea>
                    <textarea>{name}</textarea>
                    <textarea value={name}/>
                  </p>
                }
            "#},
            expect![[r#"
                error: <textarea> does not accept attribute 'children'
                  --> main.hop (line 3, col 17)
                2 |   <p>
                3 |     <textarea></textarea>
                  |                 ^^^^^^^^

                error: <textarea> does not accept attribute 'children'
                  --> main.hop (line 4, col 15)
                3 |     <textarea></textarea>
                4 |     <textarea>{name}</textarea>
                  |               ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_children_in_the_row_of_a_textarea() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Field(...rest: Omit[HtmlTextareaParams, "children"]) -> Html {
                  <textarea ...rest/>
                }
            "#},
            expect![[r#"
                error: HtmlTextareaParams has no parameter 'children'
                  --> main.hop (line 1, col 44)
                1 | fn Field(...rest: Omit[HtmlTextareaParams, "children"]) -> Html {
                  |                                            ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_children_in_the_row_of_an_iframe() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Frame(...rest: Omit[HtmlIframeParams, "children"]) -> Html {
                  <iframe ...rest/>
                }
            "#},
            expect![[r#"
                error: HtmlIframeParams has no parameter 'children'
                  --> main.hop (line 1, col 42)
                1 | fn Frame(...rest: Omit[HtmlIframeParams, "children"]) -> Html {
                  |                                          ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_self_closing_tag_on_non_void_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <div>
                    <div/>
                    <p class="a"/>
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      element(
                        tag: "div",
                        attrs: [],
                        children: concat(),
                      ),
                      element(
                        tag: "p",
                        attrs: [
                          class: escape("a"),
                        ],
                        children: concat(),
                      ),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_self_closing_tag_on_svg_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <svg>
                    <path d="M0 0"/>
                    <circle r="1"></circle>
                  </svg>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "svg",
                    attrs: [],
                    children: concat(
                      element(
                        tag: "path",
                        attrs: [
                          d: escape("M0 0"),
                        ],
                        children: concat(),
                      ),
                      element(
                        tag: "circle",
                        attrs: [
                          r: escape("1"),
                        ],
                        children: concat(),
                      ),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_string_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                page Main(name: String) {
                  fn body() -> Html {
                    <div>Hello, {name}!</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main(name: String) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Hello, "),
                        escape(name),
                        text("!"),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_with_multiple_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                page Main(name: String, age: Int) {
                  fn body() -> Html {
                    <div>Hello, {name}! You are {age.to_string()} years old.</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main(name: String, age: Int) {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("Hello, "),
                        escape(name),
                        text("! You are "),
                        escape(age.to_string()),
                        text(" years old."),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_calling_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Greeting(name: String) -> Html {
                  <div>Hello, {name}!</div>
                }

                page Main(name: String) {
                  fn body() -> Html {
                    <Greeting name={name} />
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main(name: String) {
                  fn body() -> Html {
                    Greeting(name: name)
                  }
                }

                fn Greeting(name: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      text("Hello, "),
                      escape(name),
                      text("!"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_undefined_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    <UndefinedFunction />
                  }
                }
            "#},
            expect![[r#"
                error: Function UndefinedFunction is not defined
                  --> main.hop (line 3, col 6)
                2 |   fn body() -> Html {
                3 |     <UndefinedFunction />
                  |      ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_unused_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main(unused: String) {
                  fn body() -> Html {
                    <div>Hello</div>
                  }
                }
            "#},
            expect![[r#"
                warning: Unused variable unused
                  --> main.hop (line 1, col 11)
                1 | page Main(unused: String) {
                  |           ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_undefined_parameter_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main(foo: UndefinedType) {
                  fn body() -> Html {
                    <div>Hello</div>
                  }
                }
            "#},
            expect![[r#"
                error: Type 'UndefinedType' is not defined
                  --> main.hop (line 1, col 16)
                1 | page Main(foo: UndefinedType) {
                  |                ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_function_with_undefined_return_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> I {
                  <></>
                }
            "#},
            expect![[r#"
                error: Type 'I' is not defined
                  --> main.hop (line 1, col 14)
                1 | fn Main() -> I {
                  |              ^
            "#]],
        );
    }

    #[test]
    fn accepts_self_referential_record_in_list() {
        accept(
            indoc! {r#"
                -- main.hop --
                record TreeNode {
                  value: Int,
                  children: Array[TreeNode],
                }

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  concat()
                }

                -- type registry --
                record TreeNode {
                  value: Int,
                  children: Array[TreeNode],
                }
            "#]],
        );
    }

    #[test]
    fn accepts_self_referential_enum() {
        accept(
            indoc! {r#"
                -- main.hop --
                enum Expr {
                  Literal{value: Int},
                  Neg{inner: Expr},
                }

                fn Main() -> Html {<></>}
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  concat()
                }

                -- type registry --
                enum Expr {
                  Literal {value: Int},
                  Neg {inner: Expr},
                }
            "#]],
        );
    }

    #[test]
    fn accepts_rest_on_recursive_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                    <div ...rest><Foo/></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo(...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      Foo(rest: []),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_attr_without_rest_param() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(class: String) -> Html {
                    <div class={class}></div>
                }
                page Main() {
                  fn body() -> Html {
                      <Foo class="a" data-x="y"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Foo does not accept argument 'data-x'
                  --> main.hop (line 6, col 22)
                5 |   fn body() -> Html {
                6 |       <Foo class="a" data-x="y"/>
                  |                      ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_rest_param_never_spread() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(...rest: HtmlDivParams) -> Html {
                  <div></div>
                }
            "#},
            expect![[r#"
                error: Function Foo declares rest parameter 'rest' but never spreads it
                  --> main.hop (line 1, col 8)
                1 | fn Foo(...rest: HtmlDivParams) -> Html {
                  |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_spread_without_declared_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {
                  <div ...rest></div>
                }
            "#},
            expect![[r#"
                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 2, col 8)
                1 | fn Foo() -> Html {
                2 |   <div ...rest></div>
                  |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_rest_spread_more_than_once() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                  <div ...rest><span ...rest></span></div>
                }
            "#},
            expect![[r#"
                error: Rest parameter 'rest' is spread more than once
                  --> main.hop (line 2, col 22)
                1 | fn Foo(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                2 |   <div ...rest><span ...rest></span></div>
                  |                      ^^^^^^^

                error: The rest has the parameters of <div> but is spread into <span>, write ...rest: Omit[HtmlSpanParams, "children"]
                  --> main.hop (line 2, col 22)
                1 | fn Foo(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                2 |   <div ...rest><span ...rest></span></div>
                  |                      ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_spread_in_page() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    <div ...rest></div>
                  }
                }
            "#},
            expect![[r#"
                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 3, col 10)
                2 |   fn body() -> Html {
                3 |     <div ...rest></div>
                  |          ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_spread_in_page_head() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Main() {
                  fn head() -> Html {
                    <meta ...rest/>
                  }
                  fn body() -> Html {<></>}
                }
            "#},
            expect![[r#"
                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 3, col 11)
                2 |   fn head() -> Html {
                3 |     <meta ...rest/>
                  |           ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_spread_inside_match_without_declared_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(show: Bool) -> Html {
                  match show {
                    true => <div ...rest></div>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 3, col 18)
                2 |   match show {
                3 |     true => <div ...rest></div>,
                  |                  ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_extra_attrs_when_rest_reaches_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Button(class: String, children: Html, ...rest: Omit[HtmlButtonParams, "class", "children"]) -> Html {
                    <button class={class} ...rest>{children}</button>
                }
                page Main() {
                  fn body() -> Html {
                      <Button class="p-2" data-foo="bar">Hi</Button>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Button(class: "p-2", children: concat(
                      text("Hi"),
                    ), rest: [
                      data-foo: escape("bar"),
                    ])
                  }
                }

                fn Button(class: String, children: Html, ...rest) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_forwarded_attr_not_set_on_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Button(children: Html, ...rest: Omit[HtmlButtonParams, "class", "children"]) -> Html {
                    <button class="builtin" ...rest>{children}</button>
                }
                page Main() {
                  fn body() -> Html {
                      <Button data-x="y">Hi</Button>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Button(children: concat(
                      text("Hi"),
                    ), rest: [
                      data-x: escape("y"),
                    ])
                  }
                }

                fn Button(children: Html, ...rest) -> Html {
                  element(
                    tag: "button",
                    attrs: [
                      class: escape("builtin"),
                      ...rest,
                    ],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_forwarded_attr_already_set_on_element() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(children: Html, ...rest: Omit[HtmlButtonParams, "class", "children"]) -> Html {
                    <button class="builtin" ...rest>{children}</button>
                }
                page Main() {
                  fn body() -> Html {
                      <Button class="forwarded">Hi</Button>
                  }
                }
            "#},
            expect![[r#"
                error: Function Button does not accept argument 'class'
                  --> main.hop (line 6, col 15)
                5 |   fn body() -> Html {
                6 |       <Button class="forwarded">Hi</Button>
                  |               ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_unknown_html_attr_forwarded_into_open_tail() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(class: String, ...rest: Omit[HtmlButtonParams, "class", "children"]) -> Html {
                    <button class={class} ...rest></button>
                }
                page Main() {
                  fn body() -> Html {
                      <Button class="p-2" qwerty="z"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Button does not accept argument 'qwerty'
                  --> main.hop (line 6, col 27)
                5 |   fn body() -> Html {
                6 |       <Button class="p-2" qwerty="z"/>
                  |                           ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_svg_attributes_on_forwarded_svg() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Svg(...rest: HtmlSvgParams) -> Html {
                    <svg ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Svg viewBox="0 0 100 100"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Svg(children: concat(), rest: [
                      viewBox: escape("0 0 100 100"),
                    ])
                  }
                }

                fn Svg(children: Html, ...rest) -> Html {
                  element(
                    tag: "svg",
                    attrs: [
                      ...rest,
                    ],
                    children: children,
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_required_arg_forwarded_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                    <div>{title}</div>
                }
                fn Wrapper(...rest: Params[Card]) -> Html {
                    <Card ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper title="hi"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Wrapper(title: "hi", rest: [])
                  }
                }

                fn Card(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Wrapper(title: String, ...rest) -> Html {
                  Card(title: title)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_explicit_arg_supplied_alongside_rest_spread() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                    <div>{title}</div>
                }
                fn Wrapper(...rest: Omit[Params[Card], "title"]) -> Html {
                    <Card title="explicit" ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Wrapper(rest: [])
                  }
                }

                fn Card(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Wrapper(...rest) -> Html {
                  Card(title: "explicit")
                }
            "#]],
        );
    }

    #[test]
    fn rejects_missing_required_arg_forwarded_through_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                    <div>{title}</div>
                }
                fn Wrapper(...rest: Params[Card]) -> Html {
                    <Card ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Wrapper requires arguments: title
                  --> main.hop (line 9, col 8)
                 8 |   fn body() -> Html {
                 9 |       <Wrapper/>
                   |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_type_mismatch_forwarded_through_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(count: Int) -> Html {
                    match count > 0 {
                      true => <div>positive</div>,
                      false => <></>,
                    }
                }
                fn Wrapper(...rest: Params[Card]) -> Html {
                    <Card ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper count="hi"/>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 12, col 22)
                11 |   fn body() -> Html {
                12 |       <Wrapper count="hi"/>
                   |                      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_param_rest_name_collision() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Inner(class: String, ...rest: Omit[HtmlSpanParams, "class", "children"]) -> Html {
                    <span class={class} ...rest></span>
                }
                fn Outer(class: String, ...rest: Params[Inner]) -> Html {
                    <div class={class}>
                        <Inner ...rest/>
                    </div>
                }
                page Main() {
                  fn body() -> Html {
                      <Outer class="x"/>
                  }
                }
            "#},
            expect![[r#"
                error: Parameter class is also a parameter of the rest, omit it: Omit[Params[Inner], "class"]
                  --> main.hop (line 4, col 10)
                 3 | }
                 4 | fn Outer(class: String, ...rest: Params[Inner]) -> Html {
                   |          ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_rest_forwarded_into_recursive_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Tree(x: Int) -> Html {
                    <div>
                        <Tree x={x}/>
                    </div>
                }
                fn Wrapper(...rest: Params[Tree]) -> Html {
                    <Tree ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper x={1}/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Wrapper(x: 1, rest: [])
                  }
                }

                fn Tree(x: Int) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Tree(x: x),
                    ),
                  )
                }

                fn Wrapper(x: Int, ...rest) -> Html {
                  Tree(x: x)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_record_param_forwarded_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User {
                    name: String,
                }
                fn Card(user: User) -> Html {
                    <div>{user.name}</div>
                }
                fn Wrapper(...rest: Params[Card]) -> Html {
                    <Card ...rest/>
                }
                fn Page(user: User) -> Html {
                    <Wrapper user={user}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(user: User) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(user.name),
                    ),
                  )
                }

                fn Page(user: User) -> Html {
                  Wrapper(user: user, rest: [])
                }

                fn Wrapper(user: User, ...rest) -> Html {
                  Card(user: user)
                }

                -- type registry --
                record User {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_required_args_forwarded_transitively() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                    <div>{title}</div>
                }
                fn Bar(name: String, ...rest: Params[Card]) -> Html {
                    <div>
                        {name}
                        <Card ...rest/>
                    </div>
                }
                fn Baz(...rest: Params[Bar]) -> Html {
                    <Bar ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Baz name="n" title="t"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Baz(name: "n", title: "t", rest: [])
                  }
                }

                fn Bar(name: String, title: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(name),
                      Card(title: title),
                    ),
                  )
                }

                fn Baz(name: String, title: String, ...rest) -> Html {
                  Bar(name: name, title: title, rest: [
                    ...rest,
                  ])
                }

                fn Card(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(title),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_missing_required_arg_forwarded_transitively() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                    <div>{title}</div>
                }
                fn Bar(name: String, ...rest: Params[Card]) -> Html {
                    <div>
                        {name}
                        <Card ...rest/>
                    </div>
                }
                fn Baz(...rest: Params[Bar]) -> Html {
                    <Bar ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Baz/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Baz requires arguments: name, title
                  --> main.hop (line 15, col 8)
                14 |   fn body() -> Html {
                15 |       <Baz/>
                   |        ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_missing_required_arg_through_any_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn A(id: String, ...rest: Omit[HtmlDivParams, "id", "children"]) -> Html {
                    <div id={id} ...rest></div>
                }
                fn B(...rest: Params[A]) -> Html {
                    <A ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B/>
                  }
                }
            "#},
            expect![[r#"
                error: Function B requires arguments: id
                  --> main.hop (line 9, col 8)
                 8 |   fn body() -> Html {
                 9 |       <B/>
                   |        ^
            "#]],
        );
    }

    #[test]
    fn accepts_int_param_forwarded_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(count: Int) -> Html {
                    match count > 0 {
                      true => <div>positive</div>,
                      false => <></>,
                    }
                }
                fn Wrapper(...rest: Params[Card]) -> Html {
                    <Card ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper count={3}/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Wrapper(count: 3, rest: [])
                  }
                }

                fn Card(count: Int) -> Html {
                  match gt(count, 0) {
                    true => element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        text("positive"),
                      ),
                    ),
                    false => concat(),
                  }
                }

                fn Wrapper(count: Int, ...rest) -> Html {
                  Card(count: count)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_typed_field_and_open_html_tail_in_one_forward() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn A(count: Int, ...rest: Omit[HtmlDivParams, "children"]) -> Html {
                    <div ...rest>
                        {match count > 0 {
                          true => <>positive</>,
                          false => <></>,
                        }}
                    </div>
                }
                fn B(...rest: Params[A]) -> Html {
                    <A ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B count={3} data-foo="bar"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    B(count: 3, rest: [
                      data-foo: escape("bar"),
                    ])
                  }
                }

                fn A(count: Int, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      match gt(count, 0) {
                        true => concat(
                          text("positive"),
                        ),
                        false => concat(),
                      },
                    ),
                  )
                }

                fn B(count: Int, ...rest) -> Html {
                  A(count: count, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn rejects_attr_outside_propagated_accept_set() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(class: String) -> Html {
                    <div class={class}></div>
                }
                fn Bar(...rest: Params[Foo]) -> Html {
                    <Foo ...rest/>
                }
                fn Baz(...rest: Params[Bar]) -> Html {
                    <Bar ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Baz class="a" data-x="y"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Baz does not accept argument 'data-x'
                  --> main.hop (line 12, col 22)
                11 |   fn body() -> Html {
                12 |       <Baz class="a" data-x="y"/>
                   |                      ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_attr_not_accepted_by_forwarded_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(class: String) -> Html {
                    <div class={class}></div>
                }
                fn Bar(...rest: Params[Foo]) -> Html {
                    <Foo ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Bar class="a" data-x="y"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Bar does not accept argument 'data-x'
                  --> main.hop (line 9, col 22)
                 8 |   fn body() -> Html {
                 9 |       <Bar class="a" data-x="y"/>
                   |                      ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_missing_children_forwarded_through_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html) -> Html {
                    <div>{children}</div>
                }
                fn Wrapper(...rest: Params[Foo]) -> Html {
                    <Foo ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Wrapper requires arguments: children
                  --> main.hop (line 9, col 8)
                 8 |   fn body() -> Html {
                 9 |       <Wrapper/>
                   |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_children_forwarded_transitively_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html) -> Html {
                    <div>{children}</div>
                }
                fn Bar(...rest: Params[Foo]) -> Html {
                    <Foo ...rest/>
                }
                fn Baz(...rest: Params[Bar]) -> Html {
                    <Bar ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Baz>deep</Baz>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Baz(children: concat(
                      text("deep"),
                    ), rest: [])
                  }
                }

                fn Bar(children: Html, ...rest) -> Html {
                  Foo(children: children)
                }

                fn Baz(children: Html, ...rest) -> Html {
                  Bar(children: children, rest: [
                    ...rest,
                  ])
                }

                fn Foo(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_children_when_inner_call_passes_empty_content() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html, class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                    <div class={class} ...rest>{children}</div>
                }
                fn Card(...rest: Omit[Params[Foo], "children"]) -> Html {
                    <Foo ...rest></Foo>
                }
                page Main() {
                  fn body() -> Html {
                      <Card class="a">hi</Card>
                  }
                }
            "#},
            expect![[r#"
                error: Function Card does not accept argument 'children'
                  --> main.hop (line 9, col 23)
                 8 |   fn body() -> Html {
                 9 |       <Card class="a">hi</Card>
                   |                       ^^
            "#]],
        );
    }

    #[test]
    fn accepts_children_forwarded_through_rest_when_inner_call_is_self_closing() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html, class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                    <div class={class} ...rest>{children}</div>
                }
                fn Card(...rest: Params[Foo]) -> Html {
                    <Foo ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Card class="a">hi</Card>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Card(children: concat(
                      text("hi"),
                    ), class: "a", rest: [])
                  }
                }

                fn Card(children: Html, class: String, ...rest) -> Html {
                  Foo(children: children, class: class, rest: [
                    ...rest,
                  ])
                }

                fn Foo(children: Html, class: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_children_content_when_callee_children_consumed_by_inner_body() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html, class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                    <div class={class} ...rest>{children}</div>
                }
                fn Card(...rest: Omit[Params[Foo], "children"]) -> Html {
                    <Foo ...rest>inner</Foo>
                }
                page Main() {
                  fn body() -> Html {
                      <Card class="a">hi</Card>
                  }
                }
            "#},
            expect![[r#"
                error: Function Card does not accept argument 'children'
                  --> main.hop (line 9, col 23)
                 8 |   fn body() -> Html {
                 9 |       <Card class="a">hi</Card>
                   |                       ^^
            "#]],
        );
    }

    #[test]
    fn rejects_children_through_rest_when_inner_call_passes_children() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html, ...rest: Omit[HtmlDivParams, "children"]) -> Html {
                    <div ...rest>{children}</div>
                }
                fn ByTag(...rest: Omit[Params[Foo], "children"]) -> Html {
                    <Foo ...rest>inner</Foo>
                }
                fn ByCall(...rest: Omit[Params[Foo], "children"]) -> Html {
                    Foo(children: <>inner</>, ...rest)
                }
                page Main() {
                  fn body() -> Html {
                      <>
                        <ByTag children="s"/>
                        <ByCall children="s"/>
                      </>
                  }
                }
            "#},
            expect![[r#"
                error: Function ByTag does not accept argument 'children'
                  --> main.hop (line 13, col 16)
                12 |       <>
                13 |         <ByTag children="s"/>
                   |                ^^^^^^^^

                error: Function ByCall does not accept argument 'children'
                  --> main.hop (line 14, col 17)
                13 |         <ByTag children="s"/>
                14 |         <ByCall children="s"/>
                   |                 ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_param_reserved_out_of_rest_when_callee_param_is_optional() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Inner(class?: String = "x", ...rest: Omit[HtmlSpanParams, "class", "children"]) -> Html {
                    <span class={class} ...rest></span>
                }
                fn Outer(class: String, ...rest: Omit[Params[Inner], "class"]) -> Html {
                    <div class={class}>
                        <Inner ...rest/>
                    </div>
                }
                page Main() {
                  fn body() -> Html {
                      <Outer class="x"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Outer(class: "x", rest: [])
                  }
                }

                fn Inner(class: String, ...rest) -> Html {
                  element(
                    tag: "span",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(),
                  )
                }

                fn Outer(class: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: escape(class),
                    ],
                    children: concat(
                      Inner(class: "x", rest: [
                        ...rest,
                      ]),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_intercept_and_merge_wrapper() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo(children: Html, class: String, ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                    <div class={class} ...rest>
                        {children}
                    </div>
                }
                fn Button(children: Html, class?: String = "", ...rest: Omit[Params[Foo], "class", "children"]) -> Html {
                    <Foo class={class} ...rest>
                        {children}
                    </Foo>
                }
                page Main() {
                  fn body() -> Html {
                      <Button class="primary">click</Button>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Button(children: concat(
                      text("click"),
                    ), class: "primary", rest: [])
                  }
                }

                fn Button(children: Html, class: String, ...rest) -> Html {
                  Foo(children: concat(
                    children,
                  ), class: class, rest: [
                    ...rest,
                  ])
                }

                fn Foo(children: Html, class: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_param_forwarded_and_overridden_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Inner(class?: String = "x", ...rest: Omit[HtmlSpanParams, "class", "children"]) -> Html {
                    <span class={class} ...rest></span>
                }
                fn Wrapper(...rest: Params[Inner]) -> Html {
                    <Inner ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper class="y"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Wrapper(class: "y", rest: [])
                  }
                }

                fn Inner(class: String, ...rest) -> Html {
                  element(
                    tag: "span",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(),
                  )
                }

                fn Wrapper(class: String, ...rest) -> Html {
                  Inner(class: class, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_param_chain_with_caller_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn A(class?: String = "", ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                    <div class={class} ...rest></div>
                }
                fn B(class?: String = "", ...rest: Omit[Params[A], "class"]) -> Html {
                    <A class={class} ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B class="main"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    B(class: "main", rest: [])
                  }
                }

                fn A(class: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(),
                  )
                }

                fn B(class: String, ...rest) -> Html {
                  A(class: class, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_optional_param_chain_uses_outer_fallback() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn A(class?: String = "a", ...rest: Omit[HtmlDivParams, "class", "children"]) -> Html {
                    <div class={class} ...rest></div>
                }
                fn B(class?: String = "b", ...rest: Omit[Params[A], "class"]) -> Html {
                    <A class={class} ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    B(class: "b", rest: [])
                  }
                }

                fn A(class: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      class: escape(class),
                      ...rest,
                    ],
                    children: concat(),
                  )
                }

                fn B(class: String, ...rest) -> Html {
                  A(class: class, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_forwarded_optional_param_through_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn A(label?: String = "x", ...rest: Omit[HtmlSpanParams, "children"]) -> Html {
                    <span ...rest>{label}</span>
                }
                fn B(...rest: Params[A]) -> Html {
                    <A ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    B(label: "x", rest: [])
                  }
                }

                fn A(label: String, ...rest) -> Html {
                  element(
                    tag: "span",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      escape(label),
                    ),
                  )
                }

                fn B(label: String, ...rest) -> Html {
                  A(label: label, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_forwarded_fallback_materialized_once_in_chain() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Leaf(label?: String = "x", ...rest: Omit[HtmlSpanParams, "children"]) -> Html {
                    <span ...rest>{label}</span>
                }
                fn Mid(...rest: Params[Leaf]) -> Html {
                    <Leaf ...rest/>
                }
                fn Top(...rest: Params[Mid]) -> Html {
                    <Mid ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Top/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Top(label: "x", rest: [])
                  }
                }

                fn Leaf(label: String, ...rest) -> Html {
                  element(
                    tag: "span",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      escape(label),
                    ),
                  )
                }

                fn Mid(label: String, ...rest) -> Html {
                  Leaf(label: label, rest: [
                    ...rest,
                  ])
                }

                fn Top(label: String, ...rest) -> Html {
                  Mid(label: label, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn rejects_transitive_duplicate_forwarded_attr() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Inner(...rest: Omit[HtmlSpanParams, "children"]) -> Html {
                    <span ...rest></span>
                }
                fn Wrapper(...rest: Omit[Params[Inner], "title"]) -> Html {
                    <Inner title="a" ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper title="b"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Wrapper does not accept argument 'title'
                  --> main.hop (line 9, col 16)
                 8 |   fn body() -> Html {
                 9 |       <Wrapper title="b"/>
                   |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_transitive_duplicate_forwarded_data_attr() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Inner(...rest: Omit[HtmlSpanParams, "children"]) -> Html {
                    <span ...rest></span>
                }
                fn Wrapper(...rest: Omit[Params[Inner], "data-foo"]) -> Html {
                    <Inner data-foo="a" ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper data-foo="b"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Wrapper does not accept argument 'data-foo'
                  --> main.hop (line 9, col 16)
                 8 |   fn body() -> Html {
                 9 |       <Wrapper data-foo="b"/>
                   |                ^^^^^^^^
            "#]],
        );
    }

    // A parameter written where the rest is spread is written once, so the
    // rest does not take the same name as an attribute for the callee's
    // element either.
    #[test]
    fn rejects_rest_attribute_named_like_a_parameter_written_where_the_rest_is_spread() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String, ...rest: Omit[HtmlDivParams, "children", "title"]) -> Html {
                    <div ...rest>{title}</div>
                }
                fn Wrapper(...rest: Omit[Params[Card], "title"]) -> Html {
                    <Card title="w" ...rest/>
                }
                fn CallWrapper(...rest: Omit[Params[Card], "title"]) -> Html {
                    Card(title: "w", ...rest)
                }
                page Main() {
                  fn body() -> Html {
                      <>
                        <Wrapper title="x"/>
                        <CallWrapper Title="x"/>
                      </>
                  }
                }
            "#},
            expect![[r#"
                error: Function Wrapper does not accept argument 'title'
                  --> main.hop (line 13, col 18)
                12 |       <>
                13 |         <Wrapper title="x"/>
                   |                  ^^^^^

                error: Function CallWrapper does not accept argument 'Title'
                  --> main.hop (line 14, col 22)
                13 |         <Wrapper title="x"/>
                14 |         <CallWrapper Title="x"/>
                   |                      ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_forwarded_attr_distinct_from_pinned() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Inner(...rest: Omit[HtmlSpanParams, "children"]) -> Html {
                    <span ...rest></span>
                }
                fn Wrapper(...rest: Omit[Params[Inner], "title"]) -> Html {
                    <Inner title="a" ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Wrapper lang="en"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Wrapper(rest: [
                      lang: escape("en"),
                    ])
                  }
                }

                fn Inner(...rest) -> Html {
                  element(
                    tag: "span",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(),
                  )
                }

                fn Wrapper(...rest) -> Html {
                  Inner(rest: [
                    title: escape("a"),
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn rejects_multihop_duplicate_forwarded_attr() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Inner(...rest: Omit[HtmlSpanParams, "children"]) -> Html {
                    <span ...rest></span>
                }
                fn Mid(...rest: Omit[Params[Inner], "title"]) -> Html {
                    <Inner title="a" ...rest/>
                }
                fn Outer(...rest: Params[Mid]) -> Html {
                    <Mid ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <Outer title="b"/>
                  }
                }
            "#},
            expect![[r#"
                error: Function Outer does not accept argument 'title'
                  --> main.hop (line 12, col 14)
                11 |   fn body() -> Html {
                12 |       <Outer title="b"/>
                   |              ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_param_named_like_html_attr_routed_to_param_not_tail() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn A(tabindex: Int, ...rest: Omit[HtmlDivParams, "children", "tabindex"]) -> Html {
                    <div ...rest>
                        {match tabindex > 0 {
                          true => <>focusable</>,
                          false => <></>,
                        }}
                    </div>
                }
                fn B(...rest: Params[A]) -> Html {
                    <A ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B tabindex="nope"/>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 14, col 19)
                13 |   fn body() -> Html {
                14 |       <B tabindex="nope"/>
                   |                   ^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_param_named_like_html_attr_alongside_tail_attr() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn A(tabindex: Int, ...rest: Omit[HtmlDivParams, "children", "tabindex"]) -> Html {
                    <div ...rest>
                        {match tabindex > 0 {
                          true => <>focusable</>,
                          false => <></>,
                        }}
                    </div>
                }
                fn B(...rest: Params[A]) -> Html {
                    <A ...rest/>
                }
                page Main() {
                  fn body() -> Html {
                      <B tabindex={2} data-x="y"/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    B(tabindex: 2, rest: [
                      data-x: escape("y"),
                    ])
                  }
                }

                fn A(tabindex: Int, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      match gt(tabindex, 0) {
                        true => concat(
                          text("focusable"),
                        ),
                        false => concat(),
                      },
                    ),
                  )
                }

                fn B(tabindex: Int, ...rest) -> Html {
                  A(tabindex: tabindex, rest: [
                    ...rest,
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mutually_recursive_functions() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Ping(n: Int) -> Html {
                    match n > 0 {
                      true => <Pong n={n - 1}/>,
                      false => <></>,
                    }
                }

                fn Pong(n: Int) -> Html {
                    match n > 0 {
                      true => <Ping n={n - 1}/>,
                      false => <></>,
                    }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Ping(n: Int) -> Html {
                  match gt(n, 0) {
                    true => Pong(n: sub(n, 1)),
                    false => concat(),
                  }
                }

                fn Pong(n: Int) -> Html {
                  match gt(n, 0) {
                    true => Ping(n: sub(n, 1)),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_three_function_cycle() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn A(n: Int) -> Html {
                    match n > 0 {true => <B n={n - 1}/>, false => <></>,}
                }

                fn B(n: Int) -> Html {
                    match n > 0 {true => <C n={n - 1}/>, false => <></>,}
                }

                fn C(n: Int) -> Html {
                    match n > 0 {true => <A n={n - 1}/>, false => <></>,}
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn A(n: Int) -> Html {
                  match gt(n, 0) {
                    true => B(n: sub(n, 1)),
                    false => concat(),
                  }
                }

                fn B(n: Int) -> Html {
                  match gt(n, 0) {
                    true => C(n: sub(n, 1)),
                    false => concat(),
                  }
                }

                fn C(n: Int) -> Html {
                  match gt(n, 0) {
                    true => A(n: sub(n, 1)),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_forward_markup_call() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                    <Later/>
                }

                fn Later() -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Later() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(),
                  )
                }

                fn Main() -> Html {
                  Later()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_page_calling_later_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                      <Later/>
                  }
                }

                fn Later() -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    Later()
                  }
                }

                fn Later() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_call_inside_match_arm_cycle() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Render(item: Option[Int]) -> Html {
                    match item {
                        Some(n) => <Wrap n={n}/>,
                        None => <>done</>,
                    }
                }

                fn Wrap(n: Int) -> Html {
                    <Render item={Some(n)}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Render(item: Option[Int]) -> Html {
                  match item {
                    Some(n) => Wrap(n: n),
                    None => concat(
                      text("done"),
                    ),
                  }
                }

                fn Wrap(n: Int) -> Html {
                  Render(item: Some(n))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_forwarded_into_the_function_itself() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo(...rest: Params[Foo]) -> Html {
                    <Foo ...rest/>
                }
            "#},
            expect![[r#"
                error: The row of the rest parameter of Foo depends on itself
                  --> main.hop (line 1, col 17)
                1 | fn Foo(...rest: Params[Foo]) -> Html {
                  |                 ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_rows_that_do_not_resolve() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  a: String,
                }
                fn C(...rest: Params[Item]) -> Html {
                  <div ...rest/>
                }
                fn D(...rest: Params[Missing]) -> Html {
                  <div ...rest/>
                }
                fn E(...rest: Omit[HtmlDivParams, "href", "class", "CLASS"]) -> Html {
                  <div ...rest/>
                }
            "#},
            expect![[r#"
                error: Item is not a function
                  --> main.hop (line 4, col 22)
                 3 | }
                 4 | fn C(...rest: Params[Item]) -> Html {
                   |                      ^^^^

                error: Function Missing is not defined
                  --> main.hop (line 7, col 22)
                 6 | }
                 7 | fn D(...rest: Params[Missing]) -> Html {
                   |                      ^^^^^^^

                error: HtmlDivParams has no parameter 'href'
                  --> main.hop (line 10, col 35)
                 9 | }
                10 | fn E(...rest: Omit[HtmlDivParams, "href", "class", "CLASS"]) -> Html {
                   |                                   ^^^^^^

                error: HtmlDivParams has no parameter 'CLASS'
                  --> main.hop (line 10, col 52)
                 9 | }
                10 | fn E(...rest: Omit[HtmlDivParams, "href", "class", "CLASS"]) -> Html {
                   |                                                    ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_rest_spread_into_another_base() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String, ...rest: Omit[HtmlDivParams, "children", "title"]) -> Html {
                  <div ...rest>{title}</div>
                }
                fn A(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                  <Card title="a" ...rest/>
                }
                fn B(...rest: Params[Card]) -> Html {
                  <div ...rest/>
                }
                fn C(...rest: HtmlSpanParams) -> Html {
                  <div id="c" ...rest></div>
                }
            "#},
            expect![[r#"
                error: The rest has the parameters of <div> but is spread into Card, write ...rest: Omit[Params[Card], "title"]
                  --> main.hop (line 5, col 19)
                 4 | fn A(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                 5 |   <Card title="a" ...rest/>
                   |                   ^^^^^^^

                error: The rest has the parameters of Card but is spread into <div>, write ...rest: HtmlDivParams
                  --> main.hop (line 8, col 8)
                 7 | fn B(...rest: Params[Card]) -> Html {
                 8 |   <div ...rest/>
                   |        ^^^^^^^

                error: The rest has the parameters of <span> but is spread into <div>, write ...rest: Omit[HtmlDivParams, "id", "children"]
                  --> main.hop (line 11, col 15)
                10 | fn C(...rest: HtmlSpanParams) -> Html {
                11 |   <div id="c" ...rest></div>
                   |               ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_name_written_at_the_spread_and_kept_in_the_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String) -> Html {
                  <div>{title}</div>
                }
                fn A(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                  <div id="a" ...rest></div>
                }
                fn B(...rest: Omit[HtmlDivParams, "id"]) -> Html {
                  <div id="b" ...rest>b</div>
                }
                fn C(...rest: Params[Card]) -> Html {
                  <Card title="c" ...rest/>
                }
            "#},
            expect![[r#"
                error: 'id' is written here and is also in the rest, omit it: Omit[HtmlDivParams, "children", "id"]
                  --> main.hop (line 5, col 15)
                 4 | fn A(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                 5 |   <div id="a" ...rest></div>
                   |               ^^^^^^^

                error: 'children' is written here and is also in the rest, omit it: Omit[HtmlDivParams, "id", "children"]
                  --> main.hop (line 8, col 15)
                 7 | fn B(...rest: Omit[HtmlDivParams, "id"]) -> Html {
                 8 |   <div id="b" ...rest>b</div>
                   |               ^^^^^^^

                error: 'title' is written here and is also in the rest, omit it: Omit[Params[Card], "title"]
                  --> main.hop (line 11, col 19)
                10 | fn C(...rest: Params[Card]) -> Html {
                11 |   <Card title="c" ...rest/>
                   |                   ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_rest_that_omits_a_required_parameter_not_written_at_the_spread() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(title: String, note?: String = "") -> Html {
                  <div>{title}{note}</div>
                }
                fn A(...rest: Omit[Params[Card], "title", "note"]) -> Html {
                  <Card ...rest/>
                }
            "#},
            expect![[r#"
                error: Function Card requires arguments: title
                  --> main.hop (line 5, col 4)
                4 | fn A(...rest: Omit[Params[Card], "title", "note"]) -> Html {
                5 |   <Card ...rest/>
                  |    ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_children_forwarded_into_an_element_through_a_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Frame(...rest: HtmlDivParams) -> Html {
                  <div ...rest/>
                }
                fn Main() -> Html {
                  <>
                    <Frame id="a"><p>a</p></Frame>
                    <Frame/>
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Frame(children: Html, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: children,
                  )
                }

                fn Main() -> Html {
                  concat(
                    Frame(children: concat(
                      element(
                        tag: "p",
                        attrs: [],
                        children: concat(
                          text("a"),
                        ),
                      ),
                    ), rest: [
                      id: escape("a"),
                    ]),
                    Frame(children: concat(), rest: []),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_children_forwarded_into_an_element_in_a_loop() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Frames(count: Int, ...rest: HtmlDivParams) -> Html {
                  for _ in 1..=count {
                    <div ...rest/>
                  }
                }
            "#},
            expect![[r#"
                error: Html value children is bound outside the loop it is used in
                  --> main.hop (line 3, col 6)
                2 |   for _ in 1..=count {
                3 |     <div ...rest/>
                  |      ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_extra_attribute_on_a_self_call() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Foo(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                    <div ...rest><Foo id="x"/></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo(...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [
                      ...rest,
                    ],
                    children: concat(
                      Foo(rest: [
                        id: escape("x"),
                      ]),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_rest_forwarded_into_a_cycle_member_with_an_optional_param() {
        // First and Second call each other, but their rests run straight down
        // to Leaf's div, so both tails are known. Second's signature gains
        // `title` from Leaf and First's gains it from Second.
        accept(
            indoc! {r#"
                -- main.hop --
                fn Leaf(title?: String = "d") -> Html {
                    <div>{title}</div>
                }
                fn First(...rest: Params[Second]) -> Html {
                    <Second ...rest/>
                }
                fn Second(...rest: Params[Leaf]) -> Html {
                  <>
                      <Leaf ...rest/>
                      <First/>
                  </>
                }
                page Main() {
                  fn body() -> Html {
                      <First/>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    First(title: "d", rest: [])
                  }
                }

                fn First(title: String, ...rest) -> Html {
                  Second(title: title, rest: [
                    ...rest,
                  ])
                }

                fn Leaf(title: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(title),
                    ),
                  )
                }

                fn Second(title: String, ...rest) -> Html {
                  concat(
                    Leaf(title: title),
                    First(title: "d", rest: []),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_rest_forwarded_through_a_call_cycle() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn First(n: Int, ...rest: Omit[Params[Second], "n"]) -> Html {
                    <Second n={n} ...rest/>
                }

                fn Second(n: Int) -> Html {
                    <First n={n}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn First(n: Int, ...rest) -> Html {
                  Second(n: n)
                }

                fn Second(n: Int) -> Html {
                  First(n: n, rest: [])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_rest_forwarded_into_mutually_recursive_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Outer(...rest: Params[First]) -> Html {
                    <First ...rest/>
                }

                fn First(n: Int) -> Html {
                    <Second n={n}/>
                }

                fn Second(n: Int) -> Html {
                    <First n={n}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn First(n: Int) -> Html {
                  Second(n: n)
                }

                fn Outer(n: Int, ...rest) -> Html {
                  First(n: n)
                }

                fn Second(n: Int) -> Html {
                  First(n: n)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_record_field_referencing_later_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Holder {
                    part: Widget,
                }

                fn Widget() -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                error: 'Widget' is a function and cannot be used as a type
                  --> main.hop (line 2, col 11)
                1 | record Holder {
                2 |     part: Widget,
                  |           ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_an_import_is_imported_twice() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub fn Foo() -> Html {<></>}
                -- main.hop --
                import other::Foo
                import other::Foo

                fn Main() -> Html {
                	<Foo/>
                }
            "#},
            expect![[r#"
                error: Foo is already defined
                  --> main.hop (line 2, col 15)
                1 | import other::Foo
                2 | import other::Foo
                  |               ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_is_defined_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Foo() -> Html {<></>}

                fn Foo() -> Html {<></>}
            "#},
            expect![[r#"
                error: Foo is already defined
                  --> main.hop (line 3, col 4)
                2 | 
                3 | fn Foo() -> Html {<></>}
                  |    ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_is_defined_with_the_same_name_as_an_import() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub fn Foo() -> Html {<></>
                }
                -- main.hop --
                import other::Foo

                fn Foo() -> Html {<></>}

                fn Bar() -> Html {
                	<Foo/>
                }
            "#},
            expect![[r#"
                error: Foo is already defined
                  --> main.hop (line 3, col 4)
                2 | 
                3 | fn Foo() -> Html {<></>}
                  |    ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_function_is_defined_with_the_same_name_as_a_record() {
        reject(
            indoc! {r#"
                -- main.hop --
                record User {
                  name: String,
                }

                fn User() -> Html {<></>}
            "#},
            expect![[r#"
                error: User is already defined
                  --> main.hop (line 5, col 4)
                4 | 
                5 | fn User() -> Html {<></>}
                  |    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_a_record_is_defined_with_the_same_name_as_an_import() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub record User {
                  name: String,
                }
                -- main.hop --
                import other::User

                record User {
                  name: String
                }
            "#},
            expect![[r#"
                warning: Unused import 'User'
                  --> main.hop (line 1, col 1)
                1 | import other::User
                  | ^^^^^^^^^^^^^^^^^^

                error: User is already defined
                  --> main.hop (line 3, col 8)
                2 | 
                3 | record User {
                  |        ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_enum_is_defined_with_the_same_name_as_a_record() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Color {
                    name: String,
                }

                enum Color {Red, Green, Blue}
            "#},
            expect![[r#"
                error: Color is already defined
                  --> main.hop (line 5, col 6)
                4 | 
                5 | enum Color {Red, Green, Blue}
                  |      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_record_is_defined_with_the_same_name_as_an_enum() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Color {Red, Green, Blue}

                record Color {
                    name: String,
                }
            "#},
            expect![[r#"
                error: Color is already defined
                  --> main.hop (line 3, col 8)
                2 | 
                3 | record Color {
                  |        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_function_is_defined_with_the_same_name_as_an_enum() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Color {Red, Green, Blue}

                fn Color() -> Html {<></>}
            "#},
            expect![[r#"
                error: Color is already defined
                  --> main.hop (line 3, col 4)
                2 | 
                3 | fn Color() -> Html {<></>}
                  |    ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_when_enum_is_defined_with_the_same_name_as_an_import() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub enum Color {Red, Green, Blue}
                -- main.hop --
                import other::Color

                enum Color {Red, Green, Blue}
            "#},
            expect![[r#"
                warning: Unused import 'Color'
                  --> main.hop (line 1, col 1)
                1 | import other::Color
                  | ^^^^^^^^^^^^^^^^^^^

                error: Color is already defined
                  --> main.hop (line 3, col 6)
                2 | 
                3 | enum Color {Red, Green, Blue}
                  |      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_duplicate_page_names() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Index() {
                  fn body() -> Html {
                      <div>First</div>
                  }
                }

                page Index() {
                  fn body() -> Html {
                      <div>Second</div>
                  }
                }
            "#},
            expect![[r#"
                error: Index is already defined
                  --> main.hop (line 7, col 6)
                 6 | 
                 7 | page Index() {
                   |      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_same_name_as_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Index() -> Html {
                    <div>Function</div>
                }

                page Index() {
                  fn body() -> Html {
                      <div>Entrypoint</div>
                  }
                }
            "#},
            expect![[r#"
                error: Index is already defined
                  --> main.hop (line 5, col 6)
                4 | 
                5 | page Index() {
                  |      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_same_name_as_record() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Index {
                    name: String
                }

                page Index() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }
            "#},
            expect![[r#"
                error: Index is already defined
                  --> main.hop (line 5, col 6)
                4 | 
                5 | page Index() {
                  |      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_page_with_same_name_as_enum() {
        reject(
            indoc! {r#"
                -- main.hop --
                enum Index {
                    Page,
                    Home
                }

                page Index() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }
            "#},
            expect![[r#"
                error: Index is already defined
                  --> main.hop (line 6, col 6)
                 5 | 
                 6 | page Index() {
                   |      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_import_after_record_with_same_name() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub record Foo {
                  name: String,
                }
                -- main.hop --
                record Foo {
                  name: String,
                }

                import other::Foo
            "#},
            expect![[r#"
                error: Foo is already defined
                  --> main.hop (line 5, col 15)
                4 | 
                5 | import other::Foo
                  |               ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_function_defined_with_same_name_as_page() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Index() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }

                fn Index() -> Html {<></>}
            "#},
            expect![[r#"
                error: Index is already defined
                  --> main.hop (line 7, col 4)
                6 | 
                7 | fn Index() -> Html {<></>}
                  |    ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_record_defined_with_same_name_as_page() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Index() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }

                record Index {
                    name: String
                }
            "#},
            expect![[r#"
                error: Index is already defined
                  --> main.hop (line 7, col 8)
                6 | 
                7 | record Index {
                  |        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_page_name_used_as_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Index() {
                  fn body() -> Html {
                      <div>Hello</div>
                  }
                }

                fn Main(x: Index) -> Html {
                    <div></div>
                }
            "#},
            expect![[r#"
                error: 'Index' is a page and cannot be used as a type
                  --> main.hop (line 7, col 12)
                6 | 
                7 | fn Main(x: Index) -> Html {
                  |            ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_named_arguments_in_any_order() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn label(prefix: String, count: Int) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label(count: 2, prefix: "n")}</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(label(prefix: "n", count: 2)),
                      ),
                    )
                  }
                }

                fn label(prefix: String, count: Int) -> String {
                  string_concat(prefix, count.to_string())
                }
            "#]],
        );
    }

    #[test]
    fn rejects_named_argument_the_function_does_not_declare() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn add_ten(x: Int) -> Int {
                  x + 10
                }

                page Test() {
                  fn body() -> Html {
                    <div>{add_ten(y: 1).to_string()}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Function add_ten requires arguments: x
                  --> main.hop (line 7, col 11)
                6 |   fn body() -> Html {
                7 |     <div>{add_ten(y: 1).to_string()}</div>
                  |           ^^^^^^^^^^^^^

                error: Function add_ten does not accept argument 'y'
                  --> main.hop (line 7, col 19)
                6 |   fn body() -> Html {
                7 |     <div>{add_ten(y: 1).to_string()}</div>
                  |                   ^
            "#]],
        );
    }

    #[test]
    fn rejects_argument_supplied_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn add_ten(x: Int) -> Int {
                  x + 10
                }

                page Test() {
                  fn body() -> Html {
                    <div>{add_ten(x: 1, x: 2).to_string()}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Argument 'x' is supplied more than once
                  --> main.hop (line 7, col 25)
                6 |   fn body() -> Html {
                7 |     <div>{add_ten(x: 1, x: 2).to_string()}</div>
                  |                         ^
            "#]],
        );
    }

    #[test]
    fn rejects_argument_supplied_twice_in_markup_call_as_in_call_expression() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(kind: String, ...rest: Omit[HtmlButtonParams, "class", "children"]) -> Html {
                  <button class={kind} ...rest></button>
                }

                page Test() {
                  fn body() -> Html {
                    <>
                      <Button kind="a" Kind="b"/>
                      {Button(kind: "a", "Kind": "b")}
                      <Button kind="a" id="x" ID="y"/>
                      {Button(kind: "a", id: "x", "ID": "y")}
                    </>
                  }
                }
            "#},
            expect![[r#"
                error: Argument 'Kind' is supplied more than once
                  --> main.hop (line 8, col 24)
                 7 |     <>
                 8 |       <Button kind="a" Kind="b"/>
                   |                        ^^^^

                error: Argument 'Kind' is supplied more than once
                  --> main.hop (line 9, col 26)
                 8 |       <Button kind="a" Kind="b"/>
                 9 |       {Button(kind: "a", "Kind": "b")}
                   |                          ^^^^^^

                error: Argument 'ID' is supplied more than once
                  --> main.hop (line 10, col 31)
                 9 |       {Button(kind: "a", "Kind": "b")}
                10 |       <Button kind="a" id="x" ID="y"/>
                   |                               ^^

                error: Argument 'ID' is supplied more than once
                  --> main.hop (line 11, col 35)
                10 |       <Button kind="a" id="x" ID="y"/>
                11 |       {Button(kind: "a", id: "x", "ID": "y")}
                   |                                   ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_children_used_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Repeat(children: Html) -> Html {
                  <>
                    <div class="first">
                      {children}
                    </div>
                    <div class="second">
                      {children}
                    </div>
                  </>
                }
                page Test() {
                  fn body() -> Html {
                    <Repeat>
                      <span>
                        hi
                      </span>
                    </Repeat>
                  }
                }
            "#},
            expect![[r#"
                error: Html value children is used more than once
                  --> main.hop (line 7, col 8)
                 6 |     <div class="second">
                 7 |       {children}
                   |        ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_in_a_loop_it_is_bound_outside_of() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    let star = <b>*</b>;
                    for _ in 1..=3 {
                      star
                    }
                  }
                }
            "#},
            expect![[r#"
                error: Html value star is bound outside the loop it is used in
                  --> main.hop (line 5, col 7)
                4 |     for _ in 1..=3 {
                5 |       star
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_from_a_call_used_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Countdown(n: Int) -> Html {
                  match n > 0 {
                    true => {
                      <>
                        <b>
                          {n.to_string()}
                        </b>
                        <Countdown n={n - 1}/>
                      </>
                    },
                    false => <>go</>,
                  }
                }
                page Test() {
                  fn body() -> Html {
                    let count = <Countdown n={2}/>;
                    <p>
                      {count}
                      {count}
                    </p>
                  }
                }
            "#},
            expect![[r#"
                error: Html value count is used more than once
                  --> main.hop (line 19, col 8)
                18 |       {count}
                19 |       {count}
                   |        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_from_a_loop_used_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    let stars = for _ in 1..=2 {
                      <b>*</b>
                    };
                    <p>
                      {stars}
                      {stars}
                    </p>
                  }
                }
            "#},
            expect![[r#"
                error: Html value stars is used more than once
                  --> main.hop (line 8, col 8)
                 7 |       {stars}
                 8 |       {stars}
                   |        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_from_a_match_used_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    for flag in [true, false] {
                      let mark = match flag {
                        true => <b>yes</b>,
                        false => <i>no</i>,
                      };
                      <p>
                        {mark}
                        {mark}
                      </p>
                    }
                  }
                }
            "#},
            expect![[r#"
                error: Html value mark is used more than once
                  --> main.hop (line 10, col 10)
                 9 |         {mark}
                10 |         {mark}
                   |          ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_after_a_match_that_uses_it_in_one_arm() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Pick(flag: Bool, children: Html) -> Html {
                  <>
                    {match flag {
                      true => children,
                      false => <></>,
                    }}
                    {children}
                  </>
                }
            "#},
            expect![[r#"
                error: Html value children is used more than once
                  --> main.hop (line 7, col 6)
                6 |     }}
                7 |     {children}
                  |      ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_after_a_let_that_binds_it_again() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x = <input/>;
                  let y = x;
                  <div>
                    {x}
                    {y}
                  </div>
                }
            "#},
            expect![[r#"
                error: Html value x is used more than once
                  --> main.hop (line 5, col 6)
                4 |   <div>
                5 |     {x}
                  |      ^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_after_a_block_that_returns_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x = <input/>;
                  let y = {
                    x
                  };
                  <div>
                    {x}
                    {y}
                  </div>
                }
            "#},
            expect![[r#"
                error: Html value x is used more than once
                  --> main.hop (line 7, col 6)
                 6 |   <div>
                 7 |     {x}
                   |      ^
            "#]],
        );
    }

    #[test]
    fn rejects_html_passed_to_two_calls() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  <section>
                    {children}
                  </section>
                }
                fn Main() -> Html {
                  let x = <input/>;
                  let a = Card(children: x);
                  let b = Card(children: x);
                  <div>
                    {a}
                    {b}
                  </div>
                }
            "#},
            expect![[r#"
                error: Html value x is used more than once
                  --> main.hop (line 9, col 26)
                 8 |   let a = Card(children: x);
                 9 |   let b = Card(children: x);
                   |                          ^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_after_a_lambda_call_that_returns_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let x = <input/>;
                  let id = |h: Html| -> Html { h };
                  let y = id(x);
                  <div>
                    {x}
                    {y}
                  </div>
                }
            "#},
            expect![[r#"
                error: Html value x is used more than once
                  --> main.hop (line 6, col 6)
                5 |   <div>
                6 |     {x}
                  |      ^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_in_an_arm_after_the_match_subject_uses_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(is_empty: Fn[Html, Bool], children: Html) -> Html {
                  match is_empty(children) {
                    true => <></>,
                    false => children,
                  }
                }
            "#},
            expect![[r#"
                error: A function that takes Html must return Html
                  --> main.hop (line 1, col 19)
                1 | fn Main(is_empty: Fn[Html, Bool], children: Html) -> Html {
                  |                   ^^^^^^^^^^^^^^

                error: Html value children is used more than once
                  --> main.hop (line 4, col 14)
                3 |     true => <></>,
                4 |     false => children,
                  |              ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_after_a_nested_match_that_uses_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Pick(a: Bool, b: Bool, children: Html) -> Html {
                  match a {
                    true => {
                      let inner = match b {
                        true => children,
                        false => <></>,
                      };
                      <>
                        {inner}
                        {children}
                      </>
                    },
                    false => children,
                  }
                }
            "#},
            expect![[r#"
                error: Html value children is used more than once
                  --> main.hop (line 10, col 10)
                 9 |         {inner}
                10 |         {children}
                   |          ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_supplied_alongside_a_rest_spread_and_used_again() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Callout(children: Html) -> Html {
                  <aside>
                    {children}
                  </aside>
                }
                fn Tip(children: Html, ...rest: Omit[Params[Callout], "children"]) -> Html {
                  <>
                    <Callout children={children} ...rest/>
                    {children}
                  </>
                }
            "#},
            expect![[r#"
                error: Html value children is used more than once
                  --> main.hop (line 9, col 6)
                 8 |     <Callout children={children} ...rest/>
                 9 |     {children}
                   |      ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_rest_spread_passing_on_html_in_a_loop() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Callout(children: Html) -> Html {
                  <aside>
                    {children}
                  </aside>
                }
                fn Tips(count: Int, ...rest: Params[Callout]) -> Html {
                  for _ in 1..=count {
                    <Callout ...rest/>
                  }
                }
            "#},
            expect![[r#"
                error: Html value children is bound outside the loop it is used in
                  --> main.hop (line 8, col 6)
                 7 |   for _ in 1..=count {
                 8 |     <Callout ...rest/>
                   |      ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_rest_spread_passing_on_html_outside_a_loop_and_attributes_in_a_loop() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Callout(children: Html) -> Html {
                  <aside>
                    {children}
                  </aside>
                }
                fn Tip(...rest: Params[Callout]) -> Html {
                  <Callout ...rest/>
                }
                fn Links(count: Int, ...rest: Omit[HtmlAParams, "children"]) -> Html {
                  for _ in 1..=count {
                    <a ...rest>
                      x
                    </a>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Callout(children: Html) -> Html {
                  element(
                    tag: "aside",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }

                fn Links(count: Int, ...rest) -> Html {
                  for _ in range_inclusive(1, count) {
                    element(
                      tag: "a",
                      attrs: [
                        ...rest,
                      ],
                      children: concat(
                        text("x"),
                      ),
                    )
                  }
                }

                fn Tip(children: Html, ...rest) -> Html {
                  Callout(children: children)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_html_used_once_in_each_arm_and_built_in_a_loop() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Pick(flag: Bool, children: Html) -> Html {
                  match flag {
                    true => <b>{children}</b>,
                    false => <i>{children}</i>,
                  }
                }
                fn Stars(count: Int) -> Html {
                  for _ in 1..=count {
                    let star = <b>*</b>;
                    star
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Pick(flag: Bool, children: Html) -> Html {
                  match flag {
                    true => element(
                      tag: "b",
                      attrs: [],
                      children: concat(
                        children,
                      ),
                    ),
                    false => element(
                      tag: "i",
                      attrs: [],
                      children: concat(
                        children,
                      ),
                    ),
                  }
                }

                fn Stars(count: Int) -> Html {
                  for _ in range_inclusive(1, count) {
                    let star = element(
                      tag: "b",
                      attrs: [],
                      children: concat(
                        text("*"),
                      ),
                    ) in star
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_attribute_written_twice_on_element() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    <>
                      <div class="foo" class="bar"></div>
                      <div id="a" ID="b"></div>
                      <div bogus="a" bogus="b"></div>
                    </>
                  }
                }
            "#},
            expect![[r#"
                error: Duplicate attribute 'class'
                  --> main.hop (line 4, col 24)
                3 |     <>
                4 |       <div class="foo" class="bar"></div>
                  |                        ^^^^^

                error: Duplicate attribute 'ID'
                  --> main.hop (line 5, col 19)
                4 |       <div class="foo" class="bar"></div>
                5 |       <div id="a" ID="b"></div>
                  |                   ^^

                error: <div> does not accept attribute 'bogus'
                  --> main.hop (line 6, col 12)
                5 |       <div id="a" ID="b"></div>
                6 |       <div bogus="a" bogus="b"></div>
                  |            ^^^^^

                error: Duplicate attribute 'bogus'
                  --> main.hop (line 6, col 22)
                5 |       <div id="a" ID="b"></div>
                6 |       <div bogus="a" bogus="b"></div>
                  |                      ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_named_call_missing_an_argument() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label(prefix: String, count: Int) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label(prefix: "n")}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Function label requires arguments: count
                  --> main.hop (line 7, col 11)
                6 |   fn body() -> Html {
                7 |     <div>{label(prefix: "n")}</div>
                  |           ^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_named_call_omitting_an_optional_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn label(prefix: String, count?: Int = 1) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label(prefix: "n")}</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(label(prefix: "n", count: 1)),
                      ),
                    )
                  }
                }

                fn label(prefix: String, count: Int) -> String {
                  string_concat(prefix, count.to_string())
                }
            "#]],
        );
    }

    #[test]
    fn accepts_named_call_overriding_an_optional_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn label(prefix: String, count?: Int = 1) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label(prefix: "n", count: 7)}</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(label(prefix: "n", count: 7)),
                      ),
                    )
                  }
                }

                fn label(prefix: String, count: Int) -> String {
                  string_concat(prefix, count.to_string())
                }
            "#]],
        );
    }

    #[test]
    fn accepts_named_call_omitting_every_optional_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn label(prefix?: String = "n", count?: Int = 1) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label()}</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(label(prefix: "n", count: 1)),
                      ),
                    )
                  }
                }

                fn label(prefix: String, count: Int) -> String {
                  string_concat(prefix, count.to_string())
                }
            "#]],
        );
    }

    #[test]
    fn accepts_positional_call_omitting_a_trailing_optional_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn label(prefix: String, count?: Int = 1) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label("n")}</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(label(prefix: "n", count: 1)),
                      ),
                    )
                  }
                }

                fn label(prefix: String, count: Int) -> String {
                  string_concat(prefix, count.to_string())
                }
            "#]],
        );
    }

    #[test]
    fn rejects_positional_call_with_more_arguments_than_parameters() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label(prefix?: String = "x", count?: Int = 1) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label("n", 2, 3)}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Function label expects 0 to 2 argument(s), got 3
                  --> main.hop (line 7, col 11)
                6 |   fn body() -> Html {
                7 |     <div>{label("n", 2, 3)}</div>
                  |           ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_positional_call_omitting_an_optional_param_that_precedes_a_required_param() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label(count?: Int = 1, prefix: String) -> String {
                  prefix.concat(count.to_string())
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label("n")}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Function label requires arguments: prefix
                  --> main.hop (line 7, col 11)
                6 |   fn body() -> Html {
                7 |     <div>{label("n")}</div>
                  |           ^^^^^^^^^^

                error: Expected Int got String
                  --> main.hop (line 7, col 17)
                6 |   fn body() -> Html {
                7 |     <div>{label("n")}</div>
                  |                 ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_function_fallback_value_with_wrong_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label(count?: Int = "one") -> String {
                  count.to_string()
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label(count: 2)}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 1, col 24)
                1 | fn label(count?: Int = "one") -> String {
                  |                        ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_function_fallback_value_that_is_not_constant() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn one() -> Int {
                  1
                }

                fn label(count?: Int = one()) -> String {
                  count.to_string()
                }

                page Test() {
                  fn body() -> Html {
                    <div>{label(count: 2)}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Fallback values must be constant
                  --> main.hop (line 5, col 24)
                 4 | 
                 5 | fn label(count?: Int = one()) -> String {
                   |                        ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_function_call_in_function_body_and_for_range() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn add_ten(x: Int) -> Int {
                  x + 10
                }

                fn Foo() -> Html {
                  <div>
                    {for x in 0..=add_ten(10) {
                      <>{x.to_string()}</>
                    }}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Foo() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      for x in range_inclusive(0, add_ten(x: 10)) {
                        concat(
                          escape(x.to_string()),
                        )
                      },
                    ),
                  )
                }

                fn add_ten(x: Int) -> Int {
                  add(x, 10)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_function_call_in_page_body() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn shout(name: String) -> String {
                  name
                }

                page Main() {
                  fn body() -> Html {
                    <div>{shout("hi")}</div>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Main() {
                  fn body() -> Html {
                    element(
                      tag: "div",
                      attrs: [],
                      children: concat(
                        escape(shout(name: "hi")),
                      ),
                    )
                  }
                }

                fn shout(name: String) -> String {
                  name
                }
            "#]],
        );
    }

    #[test]
    fn accepts_recursive_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn spin(n: Int) -> Int {
                  spin(n + 1)
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn spin(n: Int) -> Int {
                  spin(n: add(n, 1))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_function_call_with_wrong_argument_count() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn add_ten(x: Int) -> Int {
                  x + 10
                }

                page Main() {
                  fn body() -> Html {
                    <div>{add_ten(1, 2).to_string()}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Function add_ten expects 1 argument(s), got 2
                  --> main.hop (line 7, col 11)
                6 |   fn body() -> Html {
                7 |     <div>{add_ten(1, 2).to_string()}</div>
                  |           ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_function_call_with_wrong_argument_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn add_ten(x: Int) -> Int {
                  x + 10
                }

                page Main() {
                  fn body() -> Html {
                    <div>{add_ten("one").to_string()}</div>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 7, col 19)
                6 |   fn body() -> Html {
                7 |     <div>{add_ten("one").to_string()}</div>
                  |                   ^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_duplicate_function_names() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn foo(x: Int) -> Int {
                  x
                }

                fn foo(y: Int) -> Int {
                  y
                }
            "#},
            expect![[r#"
                error: foo is already defined
                  --> main.hop (line 5, col 4)
                4 | 
                5 | fn foo(y: Int) -> Int {
                  |    ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_function_and_function_sharing_a_snake_case_name() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn nav_bar(x: Int) -> Int {
                  x
                }

                fn NavBar() -> Html {
                  <div></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn NavBar() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(),
                  )
                }

                fn nav_bar(x: Int) -> Int {
                  x
                }
            "#]],
        );
    }

    #[test]
    fn rejects_function_body_type_mismatch() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn label() -> String {
                  42
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 2, col 3)
                1 | fn label() -> String {
                2 |   42
                  |   ^^
            "#]],
        );
    }

    #[test]
    fn accepts_markup_as_a_function_body() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn card(label: String) -> Html {
                  <div>{label}</div>
                }

                pub page Test() {
                  fn body() -> Html {
                    <>
                      {card("hello")}
                    </>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    concat(
                      card(label: "hello"),
                    )
                  }
                }

                fn card(label: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(label),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_markup_as_the_body_of_a_function_returning_a_string() {
        reject(
            indoc! {"
                -- main.hop --
                fn card() -> String {
                  <div></div>
                }

                pub page Test() {
                  fn body() -> Html {
                    <>
                      {card()}
                    </>
                  }
                }
            "},
            expect![[r#"
                error: Expected String got Html
                  --> main.hop (line 2, col 3)
                 1 | fn card() -> String {
                 2 |   <div></div>
                   |   ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_markup_as_an_argument_to_a_function() {
        accept(
            indoc! {"
                -- main.hop --
                fn wrap(children: Html) -> Html {
                  <div>{children}</div>
                }

                pub page Test() {
                  fn body() -> Html {
                    <>
                      {wrap(<span>hello</span>)}
                    </>
                  }
                }
            "},
            expect![[r#"
                -- main.hop --
                page Test() {
                  fn body() -> Html {
                    concat(
                      wrap(children: element(
                        tag: "span",
                        attrs: [],
                        children: concat(
                          text("hello"),
                        ),
                      )),
                    )
                  }
                }

                fn wrap(children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      children,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_an_undefined_function_used_inside_an_interpolation() {
        reject(
            indoc! {"
                -- main.hop --
                pub page Test() {
                  fn body() -> Html {
                    <div>{<Missing/>}</div>
                  }
                }
            "},
            expect![[r#"
                error: Function Missing is not defined
                  --> main.hop (line 3, col 12)
                2 |   fn body() -> Html {
                3 |     <div>{<Missing/>}</div>
                  |            ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_rest_spread_in_markup_inside_an_interpolation() {
        accept(
            indoc! {"
                -- main.hop --
                pub fn Inner(a: String) -> Html {
                  <div>{a}</div>
                }

                pub fn Outer(...rest: Params[Inner]) -> Html {
                  <div>{<Inner ...rest/>}</div>
                }
            "},
            expect![[r#"
                -- main.hop --
                fn Inner(a: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(a),
                    ),
                  )
                }

                fn Outer(a: String, ...rest) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Inner(a: a),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_rest_spread_in_markup_inside_an_attribute_value() {
        accept(
            indoc! {"
                -- main.hop --
                pub fn Inner(a: String) -> Html {
                  <div>{a}</div>
                }

                pub fn Slot(slot: Html) -> Html {
                  <div>{slot}</div>
                }

                pub fn Outer(...rest: Params[Inner]) -> Html {
                  <Slot slot={<Inner ...rest/>}/>
                }
            "},
            expect![[r#"
                -- main.hop --
                fn Inner(a: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(a),
                    ),
                  )
                }

                fn Outer(a: String, ...rest) -> Html {
                  Slot(slot: Inner(a: a))
                }

                fn Slot(slot: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      slot,
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_second_rest_spread_written_in_an_interpolation() {
        reject(
            indoc! {"
                -- main.hop --
                pub fn Inner(a: String) -> Html {
                  <div>{a}</div>
                }

                pub fn Outer(...rest: Omit[HtmlDivParams, \"children\"]) -> Html {
                  <div ...rest>{<Inner ...rest/>}</div>
                }
            "},
            expect![[r#"
                error: Function Inner requires arguments: a
                  --> main.hop (line 6, col 18)
                5 | pub fn Outer(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                6 |   <div ...rest>{<Inner ...rest/>}</div>
                  |                  ^^^^^

                error: Rest parameter 'rest' is spread more than once
                  --> main.hop (line 6, col 24)
                5 | pub fn Outer(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                6 |   <div ...rest>{<Inner ...rest/>}</div>
                  |                        ^^^^^^^

                error: The rest has the parameters of <div> but is spread into Inner, write ...rest: Params[Inner]
                  --> main.hop (line 6, col 24)
                5 | pub fn Outer(...rest: Omit[HtmlDivParams, "children"]) -> Html {
                6 |   <div ...rest>{<Inner ...rest/>}</div>
                  |                        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_callee_written_in_an_interpolation_declared_later() {
        accept(
            indoc! {r#"
                -- main.hop --
                pub fn Outer() -> Html {
                  <div>{<Inner a="x"/>}</div>
                }

                pub fn Inner(a: String) -> Html {
                  <div>{a}</div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Inner(a: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(a),
                    ),
                  )
                }

                fn Outer() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      Inner(a: "x"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_rest_spread_inside_a_match_arm() {
        accept(
            indoc! {"
                -- main.hop --
                pub fn Outer(flag: Bool, ...rest: Omit[HtmlDivParams, \"children\"]) -> Html {
                  match flag {
                    true => <div ...rest></div>,
                    false => <span></span>,
                  }
                }
            "},
            expect![[r#"
                -- main.hop --
                fn Outer(flag: Bool, ...rest) -> Html {
                  match flag {
                    true => element(
                      tag: "div",
                      attrs: [
                        ...rest,
                      ],
                      children: concat(),
                    ),
                    false => element(
                      tag: "span",
                      attrs: [],
                      children: concat(),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_call_as_a_function_body() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn card(label: String) -> Html {
                  <div>{label}</div>
                }

                pub fn Outer() -> Html {
                  card("hello")
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Outer() -> Html {
                  card(label: "hello")
                }

                fn card(label: String) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(label),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_parameter_as_a_function_body() {
        accept(
            indoc! {"
                -- main.hop --
                pub fn Outer(children: Html) -> Html {
                  children
                }
            "},
            expect![[r#"
                -- main.hop --
                fn Outer(children: Html) -> Html {
                  children
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_string_as_a_function_body() {
        reject(
            indoc! {r#"
                -- main.hop --
                pub fn Outer() -> Html {
                  "hello"
                }
            "#},
            expect![[r#"
                error: Expected Html got String
                  --> main.hop (line 2, col 3)
                1 | pub fn Outer() -> Html {
                2 |   "hello"
                  |   ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_string_as_a_page_body() {
        reject(
            indoc! {r#"
                -- main.hop --
                pub page Test() {
                  fn body() -> Html {
                    "hello"
                  }
                }
            "#},
            expect![[r#"
                error: Expected Html got String
                  --> main.hop (line 3, col 5)
                2 |   fn body() -> Html {
                3 |     "hello"
                  |     ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_string_as_a_page_head() {
        reject(
            indoc! {r#"
                -- main.hop --
                pub page Test() {
                  fn head() -> Html {
                    "hello"
                  }
                  fn body() -> Html {
                    <div></div>
                  }
                }
            "#},
            expect![[r#"
                error: Expected Html got String
                  --> main.hop (line 3, col 5)
                2 |   fn head() -> Html {
                3 |     "hello"
                  |     ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_function_spread_in_a_function_body() {
        reject(
            indoc! {"
                -- main.hop --
                pub fn Inner(a: String) -> Html {
                  <div>{a}</div>
                }

                fn f() -> Html {
                  <Inner ...rest/>
                }

                pub page Test() {
                  fn body() -> Html {
                    <>{f()}</>
                  }
                }
            "},
            expect![[r#"
                error: Function Inner requires arguments: a
                  --> main.hop (line 6, col 4)
                 5 | fn f() -> Html {
                 6 |   <Inner ...rest/>
                   |    ^^^^^

                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 6, col 10)
                 5 | fn f() -> Html {
                 6 |   <Inner ...rest/>
                   |          ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_spread_in_a_function_body() {
        reject(
            indoc! {"
                -- main.hop --
                fn f() -> Html {
                  <div ...rest></div>
                }

                pub page Test() {
                  fn body() -> Html {
                    <>{f()}</>
                  }
                }
            "},
            expect![[r#"
                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 2, col 8)
                1 | fn f() -> Html {
                2 |   <div ...rest></div>
                  |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn fuzz_typechecking_generated_sources_does_not_panic() {
        arbtest::arbtest(|u| {
            let source = random_source(u)?;
            let document_id = DocumentId::Project(RootContainedFilePath::new("test.hop").unwrap());
            let mut parse_errors = Vec::new();
            let module = parse(
                Document::new(document_id.clone(), source.clone()),
                &mut parse_errors,
            );
            assert!(
                parse_errors.is_empty(),
                "parse errors: {parse_errors:?}\n\nsource:\n{source}"
            );
            typecheck(
                &[(&document_id, &module)],
                &mut HashMap::new(),
                &mut TypeRegistry::default(),
                &mut HashMap::new(),
                &mut HashMap::new(),
                &mut HashMap::new(),
                &mut HashMap::new(),
                &mut HashMap::new(),
            );
            Ok(())
        });
    }
    #[test]
    fn accepts_lambdas_passed_to_function_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Rows(labels: Array[String], row: Fn[String, Int, Html]) -> Html {
                  <ul>
                    {for label in labels {
                      row(label, 1)
                    }}
                  </ul>
                }
                fn total(weight: Fn[Int, Int]) -> Int {
                  weight(2)
                }
                fn Main(labels: Array[String]) -> Html {
                  let double = |n: Int| -> Int { n * 2 };
                  <Rows labels={labels} row={|label, depth| <li>{label}{total(|n| double(n) + depth).to_string()}</li>}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(labels: Array[String]) -> Html {
                  let double = |n: Int| -> Int {
                    mul(n, 2)
                  } in Rows(labels: labels, row: |label: String, depth: Int| -> Html {
                    element(
                      tag: "li",
                      attrs: [],
                      children: concat(
                        escape(label),
                        escape(total(weight: |n: Int| -> Int {
                          add(double(n), depth)
                        }).to_string()),
                      ),
                    )
                  })
                }

                fn Rows(labels: Array[String], row: Fn[String, Int, Html]) -> Html {
                  element(
                    tag: "ul",
                    attrs: [],
                    children: concat(
                      for label in labels {
                        row(label, 1)
                      },
                    ),
                  )
                }

                fn total(weight: Fn[Int, Int]) -> Int {
                  weight(2)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_parameter_without_a_type_or_a_context() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Int {
                  let double = |n| n * 2;
                  double(2)
                }
            "#},
            expect![[r#"
                error: The type of parameter n cannot be inferred
                  --> main.hop (line 2, col 17)
                1 | fn Main() -> Int {
                2 |   let double = |n| n * 2;
                  |                 ^
            "#]],
        );
    }

    #[test]
    fn accepts_function_types_inside_other_types() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Row {
                  redraw: Fn[Html],
                }
                enum Step {
                  Apply { run: Fn[Int, Int] },
                  Skip,
                }
                fn Main(rows: Array[Fn[Int, Int]], step: Step) -> Html {
                  let row = Row { redraw: || <b></b> };
                  let pair = (|n: Int| n, Some(|n: Int| n + 1));
                  let redraw = row.redraw;
                  let (first, second) = pair;
                  let n = match second {
                    Some(f) => f(first(1)),
                    None => 0,
                  };
                  let m = match step {
                    Step::Apply { run } => run(n),
                    Step::Skip => n,
                  };
                  <>
                    {redraw()}
                    {for each in rows { <i>{each(m).to_string()}</i> }}
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(rows: Array[Fn[Int, Int]], step: Step) -> Html {
                  let row = Row {redraw: || -> Html {
                    element(
                      tag: "b",
                      attrs: [],
                      children: concat(),
                    )
                  }} in let pair = (|n: Int| -> Int {
                    n
                  }, Some(|n: Int| -> Int {
                    add(n, 1)
                  })) in let redraw = row.redraw in let (first, second) = pair in let n = match second {
                    Some(f) => f(first(1)),
                    None => 0,
                  } in let m = match step {
                    Step::Apply {run: run} => run(n),
                    Step::Skip => n,
                  } in concat(
                    redraw(),
                    for each in rows {
                      element(
                        tag: "i",
                        attrs: [],
                        children: concat(
                          escape(each(m).to_string()),
                        ),
                      )
                    },
                  )
                }

                -- type registry --
                record Row {
                  redraw: Fn[Html],
                }

                enum Step {
                  Apply {run: Fn[Int, Int]},
                  Skip,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_lambda_whose_parameters_are_inferred_from_another_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Column {
                  title: String,
                  cell: Fn[Int, Html],
                }
                enum Step {
                  Apply { run: Fn[Int, Int] },
                }
                fn Main() -> Html {
                  let columns = [Column { title: "n", cell: |n| <b>{n.to_string()}</b> }];
                  let steps: Array[Fn[Int, Int]] = [|n| n + 1];
                  let pair: Tuple[Fn[Int, Int], Option[Fn[String, String]]] =
                    (|n| n, Some(|s| s));
                  let step = Step::Apply { run: |n| n * 2 };
                  let (first, second) = pair;
                  let run = match step {
                    Step::Apply { run } => run,
                  };
                  <>
                    {for column in columns {
                      let cell = column.cell;
                      <>{column.title}{cell(run(first(1)))}</>
                    }}
                    {for each in steps { <i>{each(1).to_string()}</i> }}
                    {match second {
                      Some(f) => f("x"),
                      None => "",
                    }}
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let columns = [Column {title: "n", cell: |n: Int| -> Html {
                    element(
                      tag: "b",
                      attrs: [],
                      children: concat(
                        escape(n.to_string()),
                      ),
                    )
                  }}] in let steps = [|n: Int| -> Int {
                    add(n, 1)
                  }] in let pair = (|n: Int| -> Int {
                    n
                  }, Some(|s: String| -> String {
                    s
                  })) in let step = Step::Apply {run: |n: Int| -> Int {
                    mul(n, 2)
                  }} in let (first, second) = pair in let run = match step {
                    Step::Apply {run: run} => run,
                  } in concat(
                    for column in columns {
                      let cell = column.cell in concat(
                        escape(column.title),
                        cell(run(first(1))),
                      )
                    },
                    for each in steps {
                      element(
                        tag: "i",
                        attrs: [],
                        children: concat(
                          escape(each(1).to_string()),
                        ),
                      )
                    },
                    escape(match second {
                      Some(f) => f("x"),
                      None => "",
                    }),
                  )
                }

                -- type registry --
                record Column {
                  title: String,
                  cell: Fn[Int, Html],
                }

                enum Step {
                  Apply {run: Fn[Int, Int]},
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_of_a_type_that_holds_a_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Column {
                  cell: Fn[Int, Html],
                }
                enum Tree {
                  Leaf,
                  Node { children: Array[Tree], draw: Fn[Html] },
                }
                state fn A() -> Html {
                  let (a, set_a) = create_state((1, |n: Int| n));
                  <></>
                }
                state fn B() -> Html {
                  let (b, set_b) = create_state([Column { cell: |n| <b></b> }]);
                  <></>
                }
                state fn C() -> Html {
                  let (c, set_c) = create_state(Tree::Leaf);
                  <></>
                }
            "#},
            expect![[r#"
                error: Tuple[Int, Fn[Int, Int]] is not Storable, which create_state requires of T
                  --> main.hop (line 9, col 20)
                 8 | state fn A() -> Html {
                 9 |   let (a, set_a) = create_state((1, |n: Int| n));
                   |                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: Array[Column] is not Storable, which create_state requires of T
                  --> main.hop (line 13, col 20)
                12 | state fn B() -> Html {
                13 |   let (b, set_b) = create_state([Column { cell: |n| <b></b> }]);
                   |                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                warning: Unused variable n
                  --> main.hop (line 13, col 50)
                12 | state fn B() -> Html {
                13 |   let (b, set_b) = create_state([Column { cell: |n| <b></b> }]);
                   |                                                  ^

                error: Tree is not Storable, which create_state requires of T
                  --> main.hop (line 17, col 20)
                16 | state fn C() -> Html {
                17 |   let (c, set_c) = create_state(Tree::Leaf);
                   |                    ^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_page_parameter_of_a_type_that_holds_a_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Column {
                  cell: Fn[Int, Html],
                }
                page Main(columns: Array[Column], pair: Tuple[Int, Option[Fn[Int]]]) {
                  fn body() -> Html {
                    <></>
                  }
                }
            "#},
            expect![[r#"
                warning: Unused variable columns
                  --> main.hop (line 4, col 11)
                3 | }
                4 | page Main(columns: Array[Column], pair: Tuple[Int, Option[Fn[Int]]]) {
                  |           ^^^^^^^

                error: Array[Column] is not allowed in page parameters
                  --> main.hop (line 4, col 20)
                3 | }
                4 | page Main(columns: Array[Column], pair: Tuple[Int, Option[Fn[Int]]]) {
                  |                    ^^^^^^^^^^^^^

                warning: Unused variable pair
                  --> main.hop (line 4, col 35)
                3 | }
                4 | page Main(columns: Array[Column], pair: Tuple[Int, Option[Fn[Int]]]) {
                  |                                   ^^^^

                error: Tuple[Int, Option[Fn[Int]]] is not allowed in page parameters
                  --> main.hop (line 4, col 41)
                3 | }
                4 | page Main(columns: Array[Column], pair: Tuple[Int, Option[Fn[Int]]]) {
                  |                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_mut_fn_that_returns_a_type_that_holds_a_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Column {
                  cell: Fn[Int, Html],
                }
                mut fn columns() -> Array[Column] {
                  []
                }
                state fn Main() -> Html {
                  let pair = mut || (1, |n: Int| n);
                  <></>
                }
            "#},
            expect![[r#"
                error: A mut fn can not return Array[Column]
                  --> main.hop (line 4, col 21)
                 3 | }
                 4 | mut fn columns() -> Array[Column] {
                   |                     ^^^^^^^^^^^^^

                error: A mut fn can not return Tuple[Int, Fn[Int, Int]]
                  --> main.hop (line 8, col 21)
                 7 | state fn Main() -> Html {
                 8 |   let pair = mut || (1, |n: Int| n);
                   |                     ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_match_on_a_function_inside_another_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(pair: Tuple[Fn[Int], Int]) -> Int {
                  match pair {
                    (true, n) => n,
                    (_, n) => n,
                  }
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Fn[Int]
                  --> main.hop (line 3, col 6)
                2 |   match pair {
                3 |     (true, n) => n,
                  |      ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_functions_that_return_functions() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn curry() -> Fn[Int, Int] {
                  |n: Int| n
                }
                state fn Main(make: StateFn[StateFn[Html]]) -> Html {
                  let add = |a: Int| |b: Int| a + b;
                  let row = make();
                  let add_one = add(1);
                  let identity = curry();
                  <>{row()}{add_one(identity(2)).to_string()}</>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main(make: StateFn[StateFn[Html]]) -> Html {
                  let add = |a: Int| -> Fn[Int, Int] {
                    |b: Int| -> Int {
                      add(a, b)
                    }
                  } in let row = make() in let add_one = add(1) in let identity = curry() in concat(
                    row(),
                    escape(add_one(identity(2)).to_string()),
                  )
                }

                fn curry() -> Fn[Int, Int] {
                  |n: Int| -> Int {
                    n
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_functions_that_return_data_and_take_a_function_that_renders_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(measure: Fn[Fn[Html, Html], Int, Int]) -> Html {
                  let count = |_: Fn[Html], n: Int| n + 1;
                  <>{measure(|content| <b>{content}</b>, count(|| <i></i>, 1)).to_string()}</>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(measure: Fn[Fn[Html, Html], Int, Int]) -> Html {
                  let count = |_: Fn[Html], n: Int| -> Int {
                    add(n, 1)
                  } in concat(
                    escape(measure(|content: Html| -> Html {
                      element(
                        tag: "b",
                        attrs: [],
                        children: concat(
                          content,
                        ),
                      )
                    }, count(|| -> Html {
                      element(
                        tag: "i",
                        attrs: [],
                        children: concat(),
                      )
                    }, 1)).to_string()),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_functions_that_return_data_and_take_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(measure: Fn[Html, Int]) -> Html {
                  let count = |_: Html, n: Int| n + 1;
                  <>{measure(<b></b>).to_string()}{count(<i></i>, 1).to_string()}</>
                }
            "#},
            expect![[r#"
                error: A function that takes Html must return Html
                  --> main.hop (line 1, col 18)
                1 | fn Main(measure: Fn[Html, Int]) -> Html {
                  |                  ^^^^^^^^^^^^^

                error: Html cannot be discarded
                  --> main.hop (line 2, col 16)
                1 | fn Main(measure: Fn[Html, Int]) -> Html {
                2 |   let count = |_: Html, n: Int| n + 1;
                  |                ^

                error: A function that takes Html must return Html
                  --> main.hop (line 2, col 16)
                1 | fn Main(measure: Fn[Html, Int]) -> Html {
                2 |   let count = |_: Html, n: Int| n + 1;
                  |                ^
            "#]],
        );
    }

    #[test]
    fn rejects_a_page_parameter_of_a_function_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Home(redraw: StateFn[Html]) {
                  fn body() -> Html {
                    redraw()
                  }
                }
            "#},
            expect![[r#"
                error: StateFn[Html] is not allowed in page parameters
                  --> main.hop (line 1, col 19)
                1 | page Home(redraw: StateFn[Html]) {
                  |                   ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_match_that_produces_a_state_fn() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(bold: Bool) -> Html {
                  let wrap = match bold {
                    true => |s: String| <b>{s}</b>,
                    false => |s: String| <i>{s}</i>,
                  };
                  wrap("x")
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(bold: Bool) -> Html {
                  let wrap = match bold {
                    true => |s: String| -> Html {
                      element(
                        tag: "b",
                        attrs: [],
                        children: concat(
                          escape(s),
                        ),
                      )
                    },
                    false => |s: String| -> Html {
                      element(
                        tag: "i",
                        attrs: [],
                        children: concat(
                          escape(s),
                        ),
                      )
                    },
                  } in wrap("x")
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_match_that_produces_a_function_that_returns_a_state_fn() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main(bold: Bool) -> Html {
                  let pick = match bold {
                    true => || |s: String| <b>{s}</b>,
                    false => || |s: String| <i>{s}</i>,
                  };
                  let wrap = pick();
                  wrap("x")
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(bold: Bool) -> Html {
                  let pick = match bold {
                    true => || -> Fn[String, Html] {
                      |s: String| -> Html {
                        element(
                          tag: "b",
                          attrs: [],
                          children: concat(
                            escape(s),
                          ),
                        )
                      }
                    },
                    false => || -> Fn[String, Html] {
                      |s: String| -> Html {
                        element(
                          tag: "i",
                          attrs: [],
                          children: concat(
                            escape(s),
                          ),
                        )
                      }
                    },
                  } in let wrap = pick() in wrap("x")
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_match_whose_lambdas_take_different_numbers_of_parameters() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(double: Bool) -> Int {
                  let scale = match double {
                    true => |n: Int| n * 2,
                    false => |n: Int, m: Int| n * m,
                  };
                  scale(1)
                }
            "#},
            expect![[r#"
                error: Expected Fn[Int, Int] got Fn[Int, Int, Int]
                  --> main.hop (line 4, col 14)
                3 |     true => |n: Int| n * 2,
                4 |     false => |n: Int, m: Int| n * m,
                  |              ^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_match_whose_lambdas_have_different_modifiers() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main(flag: Bool) -> Html {
                  let (count, set_count) = create_state(0);
                  let step = match flag {
                    true => mut || set_count(|curr| curr + 1),
                    false => || (),
                  };
                  <button on:click={step}>{count.to_string()}</button>
                }
            "#},
            expect![[r#"
                warning: Unused variable count
                  --> main.hop (line 2, col 8)
                1 | state fn Main(flag: Bool) -> Html {
                2 |   let (count, set_count) = create_state(0);
                  |        ^^^^^

                error: Expected MutFn[Tuple[]] got Fn[Tuple[]]
                  --> main.hop (line 5, col 14)
                4 |     true => mut || set_count(|curr| curr + 1),
                5 |     false => || (),
                  |              ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_match_whose_lambdas_take_their_parameter_types_from_the_return_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn scale_by(double: Bool) -> Fn[Int, Int] {
                  match double {
                    true => |n| n * 2,
                    false => |n| n,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn scale_by(double: Bool) -> Fn[Int, Int] {
                  match double {
                    true => |n: Int| -> Int {
                      mul(n, 2)
                    },
                    false => |n: Int| -> Int {
                      n
                    },
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_html_used_in_a_lambda_it_is_bound_outside_of() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let star = <b>*</b>;
                  let stars = || star;
                  stars()
                }
            "#},
            expect![[r#"
                error: Html value star is bound outside the lambda it is used in
                  --> main.hop (line 3, col 18)
                2 |   let star = <b>*</b>;
                3 |   let stars = || star;
                  |                  ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_html_parameters_of_a_lambda_used_once() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  let wrap = |content: Html| <p>{content}</p>;
                  wrap(<b>*</b>)
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let wrap = |content: Html| -> Html {
                    element(
                      tag: "p",
                      attrs: [],
                      children: concat(
                        content,
                      ),
                    )
                  } in wrap(element(
                    tag: "b",
                    attrs: [],
                    children: concat(
                      text("*"),
                    ),
                  ))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_rest_spread_passing_on_html_in_a_lambda() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Callout(children: Html) -> Html {
                  <aside>
                    {children}
                  </aside>
                }
                fn Tip(...rest: Params[Callout]) -> Html {
                  let callout = || <Callout ...rest/>;
                  callout()
                }
            "#},
            expect![[r#"
                error: Html value children is bound outside the lambda it is used in
                  --> main.hop (line 7, col 21)
                6 | fn Tip(...rest: Params[Callout]) -> Html {
                7 |   let callout = || <Callout ...rest/>;
                  |                     ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_applications_that_do_not_fit_the_function_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(redraw: Fn[String, Int, Html]) -> Html {
                  <>
                    {redraw(label: "a", depth: 1)}
                    {redraw("a")}
                    {redraw("a", "b")}
                  </>
                }
            "#},
            expect![[r#"
                error: Function redraw takes its arguments by position
                  --> main.hop (line 3, col 6)
                2 |   <>
                3 |     {redraw(label: "a", depth: 1)}
                  |      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: Function redraw expects 2 argument(s), got 1
                  --> main.hop (line 4, col 6)
                3 |     {redraw(label: "a", depth: 1)}
                4 |     {redraw("a")}
                  |      ^^^^^^^^^^^

                error: Expected Int got String
                  --> main.hop (line 5, col 18)
                4 |     {redraw("a")}
                5 |     {redraw("a", "b")}
                  |                  ^^^
            "#]],
        );
    }

    #[test]
    fn accepts_imports_used_only_in_lambda_annotations() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub record Tag {
                  name: String,
                }
                pub record Item {
                  tag: Tag,
                }
                pub fn Show(redraw: Fn[Item, Tag]) -> Html {
                  <>{redraw(Item {tag: Tag {name: "x"}}).name}</>
                }
                -- main.hop --
                import other::Item
                import other::Tag
                import other::Show
                fn Main() -> Html {
                  <Show redraw={|item: Item| -> Tag { item.tag }}/>
                }
            "#},
            expect![[r#"
                -- other.hop --
                fn Show(redraw: Fn[Item, Tag]) -> Html {
                  concat(
                    escape(redraw(Item {tag: Tag {name: "x"}}).name),
                  )
                }

                -- main.hop --
                fn Main() -> Html {
                  Show(redraw: |item: Item| -> Tag {
                    item.tag
                  })
                }

                -- type registry --
                record Item {
                  tag: Tag,
                }

                record Tag {
                  name: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_lambda_parameter_patterns() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item { label: String, count: Int }
                fn Main(pairs: Array[Tuple[String, Int]], items: Array[Item], pair: Option[Tuple[Int, Int]]) -> Html {
                  let labels = items.map(|Item {label, count: _}| label);
                  let names = pairs.map(|(a, n)| format!("{}{}", a, n.to_string()));
                  let sum = pair.map(|(a, b)| a + b);
                  let show = |(a, _): Tuple[String, Int], Item {label: b, count: _}: Item| <>{a}{b}</>;
                  let ignore = |(_, _): Tuple[Int, Int]| 1;
                  <>
                    {labels.len().to_string()}
                    {names.len().to_string()}
                    {sum.unwrap_or(ignore((1, 2))).to_string()}
                    {for item in items { show(("x", 1), item) }}
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main(pairs: Array[Tuple[String, Int]], items: Array[Item], pair: Option[Tuple[Int, Int]]) -> Html {
                  let labels = items.map(|Item {label: label, count: _}: Item| -> String {
                    label
                  }) in let names = pairs.map(|(a, n): Tuple[String, Int]| -> String {
                    string_concat(a, n.to_string())
                  }) in let sum = pair.map(|(a, b): Tuple[Int, Int]| -> Int {
                    add(a, b)
                  }) in let show = |(a, _): Tuple[String, Int], Item {label: b, count: _}: Item| -> Html {
                    concat(
                      escape(a),
                      escape(b),
                    )
                  } in let ignore = |(_, _): Tuple[Int, Int]| -> Int {
                    1
                  } in concat(
                    escape(labels.len().to_string()),
                    escape(names.len().to_string()),
                    escape(Option::unwrap_or[Int](self: sum, fallback: ignore((1, 2))).to_string()),
                    for item in items {
                      show(("x", 1), item)
                    },
                  )
                }

                -- type registry --
                record Item {
                  label: String,
                  count: Int,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_parameter_pattern_that_does_not_match_every_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(items: Array[Option[Int]]) -> Html {
                  let firsts = items.map(|Some(a)| a);
                  <>{firsts.len().to_string()}</>
                }
                fn Flags(flags: Array[Tuple[Bool, Int]]) -> Html {
                  let counts = flags.map(|(true, n)| n);
                  <>{counts.len().to_string()}</>
                }
            "#},
            expect![[r#"
                error: A parameter pattern must match every value
                  --> main.hop (line 2, col 27)
                1 | fn Main(items: Array[Option[Int]]) -> Html {
                2 |   let firsts = items.map(|Some(a)| a);
                  |                           ^^^^^^^

                error: A parameter pattern must match every value
                  --> main.hop (line 6, col 28)
                5 | fn Flags(flags: Array[Tuple[Bool, Int]]) -> Html {
                6 |   let counts = flags.map(|(true, n)| n);
                  |                            ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_parameter_pattern_of_another_type_than_the_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item { label: String }
                fn Main(items: Array[String]) -> Html {
                  let labels = items.map(|Item {label}| label);
                  <>{labels.len().to_string()}</>
                }
                fn First() -> Html {
                  let first = |(a, b): Html| a;
                  first(<></>)
                }
            "#},
            expect![[r#"
                error: Pattern does not match type String
                  --> main.hop (line 3, col 27)
                2 | fn Main(items: Array[String]) -> Html {
                3 |   let labels = items.map(|Item {label}| label);
                  |                           ^^^^^^^^^^^^

                error: Pattern does not match type Html
                  --> main.hop (line 7, col 16)
                6 | fn First() -> Html {
                7 |   let first = |(a, b): Html| a;
                  |                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_parameter_pattern_without_a_type_or_a_context() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Int {
                  let first = |(a, _)| a;
                  first((1, 2))
                }
            "#},
            expect![[r#"
                error: The type of parameter (a, _) cannot be inferred
                  --> main.hop (line 2, col 16)
                1 | fn Main() -> Int {
                2 |   let first = |(a, _)| a;
                  |                ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_lambda_parameters_that_bind_a_name_twice_or_do_not_use_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn F() -> Int {
                  let f = |a: Int, a: Int| a;
                  f(1, 2)
                }
                fn G() -> Int {
                  let g = |(a, b): Tuple[Int, Int], a: Int| a + b;
                  g((1, 2), 3)
                }
                fn H() -> Int {
                  let h = |(a, a): Tuple[Int, Int]| a;
                  h((1, 2))
                }
                fn K() -> Int {
                  let k = |(a, b): Tuple[Int, Int]| a;
                  k((1, 2))
                }
            "#},
            expect![[r#"
                error: Duplicate parameter 'a'
                  --> main.hop (line 2, col 20)
                 1 | fn F() -> Int {
                 2 |   let f = |a: Int, a: Int| a;
                   |                    ^

                error: Duplicate parameter 'a'
                  --> main.hop (line 6, col 37)
                 5 | fn G() -> Int {
                 6 |   let g = |(a, b): Tuple[Int, Int], a: Int| a + b;
                   |                                     ^

                error: Variable a is bound more than once in the pattern
                  --> main.hop (line 10, col 16)
                 9 | fn H() -> Int {
                10 |   let h = |(a, a): Tuple[Int, Int]| a;
                   |                ^

                warning: Unused variable b
                  --> main.hop (line 14, col 16)
                13 | fn K() -> Int {
                14 |   let k = |(a, b): Tuple[Int, Int]| a;
                   |                ^
            "#]],
        );
    }

    #[test]
    fn accepts_imports_used_only_in_lambda_parameter_patterns() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub record Item {label: String}
                pub fn items() -> Array[Item] {
                  [Item {label: "A"}]
                }
                -- main.hop --
                import other::Item
                import other::items
                fn Main() -> Html {
                  let labels = items().map(|Item {label}| label);
                  <>{labels.len().to_string()}</>
                }
            "#},
            expect![[r#"
                -- other.hop --
                fn items() -> Array[Item] {
                  [Item {label: "A"}]
                }

                -- main.hop --
                fn Main() -> Html {
                  let labels = items().map(|Item {label: label}: Item| -> String {
                    label
                  }) in concat(
                    escape(labels.len().to_string()),
                  )
                }

                -- type registry --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_body_that_does_not_have_the_declared_result() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Int {
                  let label = |n: Int| -> String { n };
                  1
                }
            "#},
            expect![[r#"
                error: Expected String got Int
                  --> main.hop (line 2, col 36)
                1 | fn Main() -> Int {
                2 |   let label = |n: Int| -> String { n };
                  |                                    ^
            "#]],
        );
    }

    #[test]
    fn accepts_states_clicks_and_keys() {
        accept(
            indoc! {r#"
                -- main.hop --
                mut fn both(first: MutFn[Tuple[]], second: MutFn[Tuple[]]) -> Tuple[] {
                  first();
                  second()
                }
                state fn Main(ids: Array[Int]) -> Html {
                  let (count, set_count) = create_state(0);
                  let (on, set_on) = create_state(false);
                  let bump = mut || set_count(|old| old + 1);
                  let flip = mut || -> Tuple[] { set_on(|_| !on) };
                  <>
                    <button on:click={mut |_| both(bump, flip)}>
                      {count.to_string()}
                    </button>
                    {for id in ids key id {
                      <b>{id.to_string()}</b>
                    }}
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main(ids: Array[Int]) -> Html {
                  let (count, set_count) = create_state(0) in let (on, set_on) = create_state(false) in let bump = mut || -> Tuple[] {
                    set_count(|old: Int| -> Int {
                      add(old, 1)
                    })
                  } in let flip = mut || -> Tuple[] {
                    set_on(|_: Bool| -> Bool {
                      not(on)
                    })
                  } in concat(
                    element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          both(first: bump, second: flip)
                        },
                      ],
                      children: concat(
                        escape(count.to_string()),
                      ),
                    ),
                    for id in ids key id {
                      element(
                        tag: "b",
                        attrs: [],
                        children: concat(
                          escape(id.to_string()),
                        ),
                      )
                    },
                  )
                }

                mut fn both(first: MutFn[Tuple[]], second: MutFn[Tuple[]]) -> Tuple[] {
                  first(); second()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_in_a_function_or_a_lambda_that_does_not_render_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn counter() -> Int {
                  let (count, set_count) = create_state(0);
                  count
                }
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| {
                    let (last, set_last) = create_state(count);
                    set_count(|_| last + 1)
                  }}>{count.to_string()}</button>
                }
            "#},
            expect![[r#"
                warning: Unused variable set_count
                  --> main.hop (line 2, col 15)
                 1 | fn counter() -> Int {
                 2 |   let (count, set_count) = create_state(0);
                   |               ^^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 2, col 28)
                 1 | fn counter() -> Int {
                 2 |   let (count, set_count) = create_state(0);
                   |                            ^^^^^^^^^^^^^^^

                warning: Unused variable set_last
                  --> main.hop (line 8, col 16)
                 7 |   <button on:click={mut |_| {
                 8 |     let (last, set_last) = create_state(count);
                   |                ^^^^^^^^

                error: State fn called from a mut fn
                  --> main.hop (line 8, col 28)
                 7 |   <button on:click={mut |_| {
                 8 |     let (last, set_last) = create_state(count);
                   |                            ^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_an_interval_in_a_state_fn_that_returns_data() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn counter() -> Int {
                  let (x, set_x) = create_state(1);
                  create_interval(1000, mut || set_x(|old| old * 2));
                  x
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn counter() -> Int {
                  let (x, set_x) = create_state(1) in create_interval(1000, mut || -> Tuple[] {
                    set_x(|old: Int| -> Int {
                      mul(old, 2)
                    })
                  }); x
                }
            "#]],
        );
    }

    #[test]
    fn rejects_an_interval_outside_a_state_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn pure() -> Int {
                  create_interval(1000, mut || ());
                  1
                }
                mut fn effect() -> Tuple[] {
                  create_interval(1000, mut || ())
                }
                test fn ticks() -> Tuple[] {
                  create_interval(1000, mut || ())
                }
                state fn Main() -> Html {
                  <button on:click={mut |_| create_interval(1000, mut || ())}></button>
                }
            "#},
            expect![[r#"
                error: State fn called from a non-state fn
                  --> main.hop (line 2, col 3)
                 1 | fn pure() -> Int {
                 2 |   create_interval(1000, mut || ());
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: This statement has no effect here
                  --> main.hop (line 2, col 3)
                 1 | fn pure() -> Int {
                 2 |   create_interval(1000, mut || ());
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 2, col 25)
                 1 | fn pure() -> Int {
                 2 |   create_interval(1000, mut || ());
                   |                         ^^^

                error: State fn called from a mut fn
                  --> main.hop (line 6, col 3)
                 5 | mut fn effect() -> Tuple[] {
                 6 |   create_interval(1000, mut || ())
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: State fn called from a test fn
                  --> main.hop (line 9, col 3)
                 8 | test fn ticks() -> Tuple[] {
                 9 |   create_interval(1000, mut || ())
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 9, col 25)
                 8 | test fn ticks() -> Tuple[] {
                 9 |   create_interval(1000, mut || ())
                   |                         ^^^

                error: State fn called from a mut fn
                  --> main.hop (line 12, col 29)
                11 | state fn Main() -> Html {
                12 |   <button on:click={mut |_| create_interval(1000, mut || ())}></button>
                   |                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_keydown_listener_in_a_state_fn() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (last, set_last) = create_state("");
                  create_keydown_listener(mut |event| set_last(|_| event.code));
                  <b>{last}</b>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (last, set_last) = create_state("") in create_keydown_listener(mut |event: KeyboardEvent| -> Tuple[] {
                    set_last(|_: String| -> String {
                      event.code
                    })
                  }); element(
                    tag: "b",
                    attrs: [],
                    children: concat(
                      escape(last),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_keydown_listener_outside_a_state_fn_or_with_another_handler() {
        reject(
            indoc! {r#"
                -- main.hop --
                mut fn effect(handler: MutFn[KeyboardEvent, Tuple[]]) -> Tuple[] {
                  create_keydown_listener(handler)
                }
                state fn Main() -> Html {
                  create_keydown_listener(mut |_: PointerEvent| ());
                  create_keydown_listener(mut || ());
                  <b></b>
                }
            "#},
            expect![[r#"
                error: State fn called from a mut fn
                  --> main.hop (line 2, col 3)
                1 | mut fn effect(handler: MutFn[KeyboardEvent, Tuple[]]) -> Tuple[] {
                2 |   create_keydown_listener(handler)
                  |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: Expected MutFn[KeyboardEvent, Tuple[]] got MutFn[PointerEvent, Tuple[]]
                  --> main.hop (line 5, col 27)
                4 | state fn Main() -> Html {
                5 |   create_keydown_listener(mut |_: PointerEvent| ());
                  |                           ^^^^^^^^^^^^^^^^^^^^^^^^

                error: Expected MutFn[KeyboardEvent, Tuple[]] got MutFn[Tuple[]]
                  --> main.hop (line 6, col 27)
                5 |   create_keydown_listener(mut |_: PointerEvent| ());
                6 |   create_keydown_listener(mut || ());
                  |                           ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_interval_with_the_wrong_arguments() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  create_interval(1000);
                  create_interval("1000", mut || ());
                  create_interval(1000, mut |n: Int| ());
                  create_interval(1000, || ());
                  <b></b>
                }
            "#},
            expect![[r#"
                error: Function create_interval requires arguments: handler
                  --> main.hop (line 2, col 3)
                1 | state fn Main() -> Html {
                2 |   create_interval(1000);
                  |   ^^^^^^^^^^^^^^^^^^^^^

                error: Expected Int got String
                  --> main.hop (line 3, col 19)
                2 |   create_interval(1000);
                3 |   create_interval("1000", mut || ());
                  |                   ^^^^^^

                error: Expected MutFn[Tuple[]] got MutFn[Int, Tuple[]]
                  --> main.hop (line 4, col 25)
                3 |   create_interval("1000", mut || ());
                4 |   create_interval(1000, mut |n: Int| ());
                  |                         ^^^^^^^^^^^^^^^

                warning: Unused variable n
                  --> main.hop (line 4, col 30)
                3 |   create_interval("1000", mut || ());
                4 |   create_interval(1000, mut |n: Int| ());
                  |                              ^

                error: Expected MutFn[Tuple[]] got Fn[Tuple[]]
                  --> main.hop (line 5, col 25)
                4 |   create_interval(1000, mut |n: Int| ());
                5 |   create_interval(1000, || ());
                  |                         ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_in_a_block_that_returns_a_lambda_that_renders_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let row = {
                    let (open, set_open) = create_state(false);
                    |label: String| <li on:click={mut |_| set_open(|_| !open)}>{label}</li>
                  };
                  <ul>{row("a")}{row("b")}</ul>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let row = let (open, set_open) = create_state(false) in |label: String| -> Html {
                    element(
                      tag: "li",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          set_open(|_: Bool| -> Bool {
                            not(open)
                          })
                        },
                      ],
                      children: concat(
                        escape(label),
                      ),
                    )
                  } in element(
                    tag: "ul",
                    attrs: [],
                    children: concat(
                      row("a"),
                      row("b"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_in_an_arm_of_a_match_that_renders_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main(open: Bool) -> Html {
                  match open {
                    true => {
                      let (count, set_count) = create_state(0);
                      <button on:click={mut |_| set_count(|old| old + 1)}>{count.to_string()}</button>
                    },
                    false => <i>closed</i>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main(open: Bool) -> Html {
                  match open {
                    true => let (count, set_count) = create_state(0) in element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          set_count(|old: Int| -> Int {
                            add(old, 1)
                          })
                        },
                      ],
                      children: concat(
                        escape(count.to_string()),
                      ),
                    ),
                    false => element(
                      tag: "i",
                      attrs: [],
                      children: concat(
                        text("closed"),
                      ),
                    ),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_in_a_lambda_that_renders_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let row = state |label: String| {
                    let (open, set_open) = create_state(false);
                    <li on:click={mut |_| set_open(|_| !open)}>{label}</li>
                  };
                  <ul>{row("a")}{row("b")}</ul>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let row = state |label: String| -> Html {
                    let (open, set_open) = create_state(false) in element(
                      tag: "li",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          set_open(|_: Bool| -> Bool {
                            not(open)
                          })
                        },
                      ],
                      children: concat(
                        escape(label),
                      ),
                    )
                  } in element(
                    tag: "ul",
                    attrs: [],
                    children: concat(
                      row("a"),
                      row("b"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_key_that_binds_a_state_or_is_neither_an_int_nor_a_string() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Seen(ids: Array[Int]) -> Html {
                  for id in ids key {
                    let (seen, set_seen) = create_state(id);
                    seen
                  } {
                    <b>{id.to_string()}</b>
                  }
                }
                fn Positive(ids: Array[Int]) -> Html {
                  for id in ids key id > 0 {
                    <b>{id.to_string()}</b>
                  }
                }
            "#},
            expect![[r#"
                warning: Unused variable set_seen
                  --> main.hop (line 3, col 16)
                 2 |   for id in ids key {
                 3 |     let (seen, set_seen) = create_state(id);
                   |                ^^^^^^^^

                error: State fn called in a key
                  --> main.hop (line 3, col 28)
                 2 |   for id in ids key {
                 3 |     let (seen, set_seen) = create_state(id);
                   |                            ^^^^^^^^^^^^^^^^

                error: Expected Int or String got Bool
                  --> main.hop (line 10, col 21)
                 9 | fn Positive(ids: Array[Int]) -> Html {
                10 |   for id in ids key id > 0 {
                   |                     ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_click_handler_of_another_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  <>
                    <button on:click={|| count + 1}>{count.to_string()}</button>
                    <button on:click="go()">x</button>
                    <button on:click>y</button>
                  </>
                }
            "#},
            expect![[r#"
                warning: Unused variable set_count
                  --> main.hop (line 2, col 15)
                1 | state fn Main() -> Html {
                2 |   let (count, set_count) = create_state(0);
                  |               ^^^^^^^^^

                error: Expected MutFn[PointerEvent, Tuple[]] got Fn[Int]
                  --> main.hop (line 4, col 23)
                3 |   <>
                4 |     <button on:click={|| count + 1}>{count.to_string()}</button>
                  |                       ^^^^^^^^^^^^

                error: Expected MutFn[PointerEvent, Tuple[]] got String
                  --> main.hop (line 5, col 22)
                4 |     <button on:click={|| count + 1}>{count.to_string()}</button>
                5 |     <button on:click="go()">x</button>
                  |                      ^^^^^^

                error: Attribute 'on:click' needs a value
                  --> main.hop (line 6, col 13)
                5 |     <button on:click="go()">x</button>
                6 |     <button on:click>y</button>
                  |             ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_click_handler_of_another_type_or_already_written_through_a_rest() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
                  <button ...rest></button>
                }
                state fn Tracked(...rest: Omit[HtmlButtonParams, "on:click", "children"]) -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| set_count(|n| n + 1)} ...rest>{count.to_string()}</button>
                }
                fn Main() -> Html {
                  <>
                    <Button on:click="go()"/>
                    <Button on:click={|| 1}/>
                    <Tracked on:click={mut |_| ()}/>
                  </>
                }
            "#},
            expect![[r#"
                error: Expected MutFn[PointerEvent, Tuple[]] got String
                  --> main.hop (line 10, col 22)
                 9 |   <>
                10 |     <Button on:click="go()"/>
                   |                      ^^^^^^

                error: Expected MutFn[PointerEvent, Tuple[]] got Fn[Int]
                  --> main.hop (line 11, col 23)
                10 |     <Button on:click="go()"/>
                11 |     <Button on:click={|| 1}/>
                   |                       ^^^^

                error: Function Tracked does not accept argument 'on:click'
                  --> main.hop (line 12, col 14)
                11 |     <Button on:click={|| 1}/>
                12 |     <Tracked on:click={mut |_| ()}/>
                   |              ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_second_click_handler_and_a_click_handler_on_a_markup_call() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Button(children: Html) -> Html {
                  <button>{children}</button>
                }
                state fn Twice() -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| set_count(|_| 1)} on:click={mut |_| set_count(|_| 2)}>
                    {count.to_string()}
                  </button>
                }
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  <Button on:click={mut |_| set_count(|old| old + 1)}>{count.to_string()}</Button>
                }
            "#},
            expect![[r#"
                error: Duplicate attribute 'on:click'
                  --> main.hop (line 6, col 47)
                 5 |   let (count, set_count) = create_state(0);
                 6 |   <button on:click={mut |_| set_count(|_| 1)} on:click={mut |_| set_count(|_| 2)}>
                   |                                               ^^^^^^^^

                warning: Unused variable set_count
                  --> main.hop (line 11, col 15)
                10 | state fn Main() -> Html {
                11 |   let (count, set_count) = create_state(0);
                   |               ^^^^^^^^^

                error: Function Button does not accept argument 'on:click'
                  --> main.hop (line 12, col 11)
                11 |   let (count, set_count) = create_state(0);
                12 |   <Button on:click={mut |_| set_count(|old| old + 1)}>{count.to_string()}</Button>
                   |           ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_mut_fn_inside_another_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Listed() -> Html {
                  let (count, set_count) = create_state(0);
                  let writes = [mut |_: PointerEvent| set_count(|_| 1)];
                  <>
                    {for write in writes { <button on:click={write}></button> }}
                    <b>{count.to_string()}</b>
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Listed() -> Html {
                  let (count, set_count) = create_state(0) in let writes = [mut |_: PointerEvent| -> Tuple[] {
                    set_count(|_: Int| -> Int {
                      1
                    })
                  }] in concat(
                    for write in writes {
                      element(
                        tag: "button",
                        attrs: [
                          on:click: write,
                        ],
                        children: concat(),
                      )
                    },
                    element(
                      tag: "b",
                      attrs: [],
                      children: concat(
                        escape(count.to_string()),
                      ),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_mut_functions_statements_and_setters() {
        accept(
            indoc! {r#"
                -- main.hop --
                mut fn twice(press: MutFn[Tuple[]]) -> Tuple[] {
                  press();
                  press()
                }
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0);
                  let bump = mut || set_count(|old| old + 1);
                  <button on:click={mut |_| {
                    twice(bump);
                    match count > 2 {true => set_count(|_| 0), false => ()}
                  }}>{count.to_string()}</button>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (count, set_count) = create_state(0) in let bump = mut || -> Tuple[] {
                    set_count(|old: Int| -> Int {
                      add(old, 1)
                    })
                  } in element(
                    tag: "button",
                    attrs: [
                      on:click: mut |_: PointerEvent| -> Tuple[] {
                        twice(press: bump); match gt(count, 2) {
                          true => set_count(|_: Int| -> Int {
                            0
                          }),
                          false => (),
                        }
                      },
                    ],
                    children: concat(
                      escape(count.to_string()),
                    ),
                  )
                }

                mut fn twice(press: MutFn[Tuple[]]) -> Tuple[] {
                  press(); press()
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_mut_fn_that_returns_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                mut fn reset() -> Html {
                  <b>x</b>
                }
            "#},
            expect![[r#"
                error: A mut fn can not return Html
                  --> main.hop (line 1, col 19)
                1 | mut fn reset() -> Html {
                  |                   ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_state_on_functions_that_return_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(content: Fn[Html]) -> Html {
                  let row = |label: String| -> Html { <li>{label}</li> };
                  <ul>{content()}{row("a")}</ul>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(content: Fn[Html]) -> Html {
                  let row = |label: String| -> Html {
                    element(
                      tag: "li",
                      attrs: [],
                      children: concat(
                        escape(label),
                      ),
                    )
                  } in element(
                    tag: "ul",
                    attrs: [],
                    children: concat(
                      content(),
                      row("a"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_calls_of_state_functions_outside_what_renders() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn first(start: Int) -> Int {
                  let (value, set_value) = create_state(start);
                  value
                }
                fn pure(n: Int) -> Int {
                  first(n)
                }
                state fn Main(items: Array[Int]) -> Html {
                  let (a, set_a) = create_state(1);
                  let later = state || -> Int { 2 };
                  let f = || -> Int { first(3) };
                  let g = || later();
                  <>
                    {f().to_string()}{g().to_string()}
                    {for item in items key first(item) {
                      <i>{a.to_string()}</i>
                    }}
                    <b on:click={mut |_| { let next = first(4); set_a(|_| next) }}>x</b>
                  </>
                }
            "#},
            expect![[r#"
                warning: Unused variable set_value
                  --> main.hop (line 2, col 15)
                 1 | state fn first(start: Int) -> Int {
                 2 |   let (value, set_value) = create_state(start);
                   |               ^^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 6, col 3)
                 5 | fn pure(n: Int) -> Int {
                 6 |   first(n)
                   |   ^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 11, col 23)
                10 |   let later = state || -> Int { 2 };
                11 |   let f = || -> Int { first(3) };
                   |                       ^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 12, col 14)
                11 |   let f = || -> Int { first(3) };
                12 |   let g = || later();
                   |              ^^^^^^^

                error: State fn called in a key
                  --> main.hop (line 15, col 28)
                14 |     {f().to_string()}{g().to_string()}
                15 |     {for item in items key first(item) {
                   |                            ^^^^^^^^^^^

                error: State fn called from a mut fn
                  --> main.hop (line 18, col 39)
                17 |     }}
                18 |     <b on:click={mut |_| { let next = first(4); set_a(|_| next) }}>x</b>
                   |                                       ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_closure_that_does_not_render_where_one_that_renders_is_expected() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Show(count: StateFn[Int]) -> Html {
                  <p>{count().to_string()}</p>
                }
                state fn Main() -> Html {
                  <Show count={|| -> Int { 1 }}/>
                }
            "#},
            expect![[r#"
                error: Expected StateFn[Int] got Fn[Int]
                  --> main.hop (line 5, col 16)
                4 | state fn Main() -> Html {
                5 |   <Show count={|| -> Int { 1 }}/>
                  |                ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_in_a_loop_of_a_lambda_only_if_the_lambda_returns_a_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let rows = state || <>{for i in [1] { let (c, set_c) = create_state(i); <p>{c.to_string()}</p> }}</>;
                  let count = || {
                    let shown = <>{for i in [1] { let (c, set_c) = create_state(i); <p>{c.to_string()}</p> }}</>;
                    1
                  };
                  <>{rows()}{count().to_string()}</>
                }
            "#},
            expect![[r#"
                warning: Unused variable set_c
                  --> main.hop (line 2, col 49)
                1 | state fn Main() -> Html {
                2 |   let rows = state || <>{for i in [1] { let (c, set_c) = create_state(i); <p>{c.to_string()}</p> }}</>;
                  |                                                 ^^^^^

                error: Html value shown is never used
                  --> main.hop (line 4, col 9)
                3 |   let count = || {
                4 |     let shown = <>{for i in [1] { let (c, set_c) = create_state(i); <p>{c.to_string()}</p> }}</>;
                  |         ^^^^^

                warning: Unused variable set_c
                  --> main.hop (line 4, col 43)
                3 |   let count = || {
                4 |     let shown = <>{for i in [1] { let (c, set_c) = create_state(i); <p>{c.to_string()}</p> }}</>;
                  |                                           ^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 4, col 52)
                3 |   let count = || {
                4 |     let shown = <>{for i in [1] { let (c, set_c) = create_state(i); <p>{c.to_string()}</p> }}</>;
                  |                                                    ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_statement_outside_a_mut_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn double(n: Int) -> Int {
                  n + 1;
                  n * 2
                }
            "#},
            expect![[r#"
                error: This statement has no effect here
                  --> main.hop (line 2, col 3)
                1 | fn double(n: Int) -> Int {
                2 |   n + 1;
                  |   ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_a_mut_fn_outside_a_mut_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                mut fn seven() -> Int {
                  7
                }
                fn Main() -> Html {
                  <b>{seven().to_string()}</b>
                }
            "#},
            expect![[r#"
                error: Call to a mut fn from a non-mut fn
                  --> main.hop (line 5, col 7)
                4 | fn Main() -> Html {
                5 |   <b>{seven().to_string()}</b>
                  |       ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_application_of_a_mut_closure_outside_a_mut_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main(next: MutFn[Int]) -> Html {
                  <b>{next().to_string()}</b>
                }
            "#},
            expect![[r#"
                error: Call to a mut fn from a non-mut fn
                  --> main.hop (line 2, col 7)
                1 | fn Main(next: MutFn[Int]) -> Html {
                2 |   <b>{next().to_string()}</b>
                  |       ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_mut_lambda_outside_a_state_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <button on:click={mut |event| event.prevent_default()}>A</button>
                }
                fn handler() -> MutFn[PointerEvent, Tuple[]] {
                  mut |_| ()
                }
                fn Row(label: String) -> Html {
                  let show = |text: String| <button on:click={mut |_| ()}>{text}</button>;
                  show(label)
                }
                fn Wrap(on_press: MutFn[Tuple[]]) -> Html {
                  <button on:click={mut |_| on_press()}>A</button>
                }
                page Test {
                  fn body() -> Html {
                    <button on:click={mut |_| ()}>B</button>
                  }
                }
            "#},
            expect![[r#"
                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 2, col 21)
                 1 | fn Main() -> Html {
                 2 |   <button on:click={mut |event| event.prevent_default()}>A</button>
                   |                     ^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 5, col 3)
                 4 | fn handler() -> MutFn[PointerEvent, Tuple[]] {
                 5 |   mut |_| ()
                   |   ^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 8, col 47)
                 7 | fn Row(label: String) -> Html {
                 8 |   let show = |text: String| <button on:click={mut |_| ()}>{text}</button>;
                   |                                               ^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 12, col 21)
                11 | fn Wrap(on_press: MutFn[Tuple[]]) -> Html {
                12 |   <button on:click={mut |_| on_press()}>A</button>
                   |                     ^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 16, col 23)
                15 |   fn body() -> Html {
                16 |     <button on:click={mut |_| ()}>B</button>
                   |                       ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_fn_called_outside_a_state_fn_with_what_is_not_data() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                  size: Fn[Int, Int],
                }
                state fn Panel(label: String, children: Html) -> Html {
                  <div>{label}{children}</div>
                }
                state fn Pick(item: Item) -> Html {
                  <b>{item.label}</b>
                }
                state fn Card(children?: Html = <></>) -> Html {
                  <section>{children}</section>
                }
                state fn Press(...rest: HtmlButtonParams) -> Html {
                  <button ...rest/>
                }
                fn Wrap(...rest: Params[Panel]) -> Html {
                  <Panel ...rest/>
                }
                fn Row(on_select: MutFn[PointerEvent, Tuple[]], item: Item) -> Html {
                  <>
                    <Panel label="A"><i>B</i></Panel>
                    <Pick item={item}/>
                    <Card/>
                    <Press on:click={on_select}/>
                  </>
                }
            "#},
            expect![[r#"
                error: A state fn called outside a state fn can only take data, but children is Html
                  --> main.hop (line 18, col 4)
                17 | fn Wrap(...rest: Params[Panel]) -> Html {
                18 |   <Panel ...rest/>
                   |    ^^^^^

                error: A state fn called outside a state fn can only take data, but children is Html
                  --> main.hop (line 22, col 22)
                21 |   <>
                22 |     <Panel label="A"><i>B</i></Panel>
                   |                      ^^^^^^^^

                error: A state fn called outside a state fn can only take data, but item is Item
                  --> main.hop (line 23, col 17)
                22 |     <Panel label="A"><i>B</i></Panel>
                23 |     <Pick item={item}/>
                   |                 ^^^^

                error: A state fn called outside a state fn can only take data, but the fallback of children is Html
                  --> main.hop (line 24, col 6)
                23 |     <Pick item={item}/>
                24 |     <Card/>
                   |      ^^^^

                error: A state fn called outside a state fn can only take data, but the fallback of children is Html
                  --> main.hop (line 25, col 6)
                24 |     <Card/>
                25 |     <Press on:click={on_select}/>
                   |      ^^^^^

                error: A state fn called outside a state fn can only take data, but on:click is MutFn[PointerEvent, Tuple[]]
                  --> main.hop (line 25, col 22)
                24 |     <Card/>
                25 |     <Press on:click={on_select}/>
                   |                      ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_fn_method_called_outside_a_state_fn_on_what_is_not_data() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                  size: Fn[Int, Int],
                }
                impl Item {
                  state fn card(self) -> Html {
                    <b>{self.label}</b>
                  }
                }
                fn Row(item: Item) -> Html {
                  item.card()
                }
            "#},
            expect![[r#"
                error: A state fn called outside a state fn can only take data, but self is Item
                  --> main.hop (line 11, col 3)
                10 | fn Row(item: Item) -> Html {
                11 |   item.card()
                   |   ^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_fn_called_outside_a_state_fn_with_data() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                  sizes: Array[Int],
                }
                state fn Panel(label: String, children: Html) -> Html {
                  <div>{label}{children}</div>
                }
                state fn Pick(item: Item, open?: Bool = false) -> Html {
                  let (shown, set_shown) = create_state(open);
                  let toggle = mut |_: PointerEvent| set_shown(|curr| !curr);
                  <button on:click={toggle}>{item.label}{match shown { true => "A", false => "B" }}</button>
                }
                state fn Outer(item: Item) -> Html {
                  let wrap = |label: String| <Panel label={label}><b>{label}</b></Panel>;
                  <Panel label="A"><Pick item={item}/>{wrap(item.label)}</Panel>
                }
                fn Row(item: Item) -> Html {
                  <>
                    <Pick item={item}/>
                    <Outer item={item}/>
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Outer(item: Item) -> Html {
                  let wrap = |label: String| -> Html {
                    Panel(label: label, children: concat(
                      element(
                        tag: "b",
                        attrs: [],
                        children: concat(
                          escape(label),
                        ),
                      ),
                    ))
                  } in Panel(label: "A", children: concat(
                    Pick(item: item, open: false),
                    wrap(item.label),
                  ))
                }

                state fn Panel(label: String, children: Html) -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(
                      escape(label),
                      children,
                    ),
                  )
                }

                state fn Pick(item: Item, open: Bool) -> Html {
                  let (shown, set_shown) = create_state(open) in let toggle = mut |_: PointerEvent| -> Tuple[] {
                    set_shown(|curr: Bool| -> Bool {
                      not(curr)
                    })
                  } in element(
                    tag: "button",
                    attrs: [
                      on:click: toggle,
                    ],
                    children: concat(
                      escape(item.label),
                      escape(match shown {
                        true => "A",
                        false => "B",
                      }),
                    ),
                  )
                }

                fn Row(item: Item) -> Html {
                  concat(
                    island Pick(item: item, open: false),
                    island Outer(item: item),
                  )
                }

                -- type registry --
                record Item {
                  label: String,
                  sizes: Array[Int],
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_lambda_outside_a_state_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                  show: StateFn[Html],
                }
                fn item(label: String) -> Item {
                  Item {
                    label: label,
                    show: state || <b>{label}</b>,
                  }
                }
                fn Row(label: String) -> Html {
                  let show = || {
                    let inner = state || <b>{label}</b>;
                    inner()
                  };
                  show()
                }
                page Test {
                  fn body() -> Html {
                    let show = state || <b>A</b>;
                    show()
                  }
                }
            "#},
            expect![[r#"
                error: A state lambda can only be constructed inside a state fn
                  --> main.hop (line 8, col 11)
                 7 |     label: label,
                 8 |     show: state || <b>{label}</b>,
                   |           ^^^^^

                error: A state lambda can only be constructed inside a state fn
                  --> main.hop (line 13, col 17)
                12 |   let show = || {
                13 |     let inner = state || <b>{label}</b>;
                   |                 ^^^^^

                error: A state lambda can only be constructed inside a state fn
                  --> main.hop (line 20, col 16)
                19 |   fn body() -> Html {
                20 |     let show = state || <b>A</b>;
                   |                ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_mut_lambda_inside_a_state_fn_a_state_lambda_or_a_mut_fn() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main(label: String) -> Html {
                  let show = |text: String| <button on:click={mut |_| ()}>{text}</button>;
                  show(label)
                }
                state fn make() -> StateFn[Html] {
                  state || -> Html { <button on:click={mut |_| ()}>A</button> }
                }
                mut fn run(next: MutFn[Tuple[]]) -> Tuple[] {
                  let again = mut || next();
                  again()
                }
                page Test {
                  state fn body() -> Html {
                    <button on:click={mut |_| ()}>B</button>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Test() {
                  state fn body() -> Html {
                    element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          ()
                        },
                      ],
                      children: concat(
                        text("B"),
                      ),
                    )
                  }
                }

                state fn Main(label: String) -> Html {
                  let show = |text: String| -> Html {
                    element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          ()
                        },
                      ],
                      children: concat(
                        escape(text),
                      ),
                    )
                  } in show(label)
                }

                state fn make() -> StateFn[Html] {
                  state || -> Html {
                    element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          ()
                        },
                      ],
                      children: concat(
                        text("A"),
                      ),
                    )
                  }
                }

                mut fn run(next: MutFn[Tuple[]]) -> Tuple[] {
                  let again = mut || -> Tuple[] {
                    next()
                  } in again()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_as_a_value_and_a_mut_fn() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (count, set_count) = create_state(0);
                  <button on:click={mut |_| set_count(|curr| curr + 1)}>
                    {count.to_string()}
                  </button>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (count, set_count) = create_state(0) in element(
                    tag: "button",
                    attrs: [
                      on:click: mut |_: PointerEvent| -> Tuple[] {
                        set_count(|curr: Int| -> Int {
                          add(curr, 1)
                        })
                      },
                    ],
                    children: concat(
                      escape(count.to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_outside_a_state_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn plain() -> Int {
                  let (count, set_count) = create_state(0);
                  count
                }
                mut fn writer() -> Tuple[] {
                  let (count, set_count) = create_state(0);
                  set_count(|_| count)
                }
            "#},
            expect![[r#"
                warning: Unused variable set_count
                  --> main.hop (line 2, col 15)
                1 | fn plain() -> Int {
                2 |   let (count, set_count) = create_state(0);
                  |               ^^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 2, col 28)
                1 | fn plain() -> Int {
                2 |   let (count, set_count) = create_state(0);
                  |                            ^^^^^^^^^^^^^^^

                error: State fn called from a mut fn
                  --> main.hop (line 6, col 28)
                5 | mut fn writer() -> Tuple[] {
                6 |   let (count, set_count) = create_state(0);
                  |                            ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_discarding_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(children: Html) -> Html {
                  let wrap = |_: Html| <i></i>;
                  <>{wrap(<u></u>)}{children}</>
                }
                state fn Panel() -> Html {
                  <p></p>;
                  <div></div>
                }
                mut fn press() -> Tuple[] {
                  Card(children: <p></p>);
                  ()
                }
            "#},
            expect![[r#"
                error: Html cannot be discarded
                  --> main.hop (line 2, col 15)
                 1 | fn Card(children: Html) -> Html {
                 2 |   let wrap = |_: Html| <i></i>;
                   |               ^

                error: Html cannot be discarded
                  --> main.hop (line 6, col 3)
                 5 | state fn Panel() -> Html {
                 6 |   <p></p>;
                   |   ^^^^^^^^

                error: Html cannot be discarded
                  --> main.hop (line 10, col 3)
                 9 | mut fn press() -> Tuple[] {
                10 |   Card(children: <p></p>);
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_html_parameters_of_what_computes_a_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn sink(icon: Html, n: Int) -> Int {
                  match n <= 0 {
                    true => 0,
                    false => sink(icon, n - 1),
                  }
                }
                fn Card(children: Html) -> Html {
                  children
                }
                fn width(...rest: Params[Card]) -> Int {
                  let shown = Card(...rest);
                  0
                }
                fn Main(measure: Fn[Html, Int]) -> Html {
                  let size = |icon: Html| sink(icon, 1);
                  <p>{size(<b></b>).to_string()}{measure(<i></i>).to_string()}</p>
                }
            "#},
            expect![[r#"
                error: A function that takes Html must return Html
                  --> main.hop (line 1, col 9)
                 1 | fn sink(icon: Html, n: Int) -> Int {
                   |         ^^^^

                error: A function that takes Html must return Html
                  --> main.hop (line 10, col 10)
                 9 | }
                10 | fn width(...rest: Params[Card]) -> Int {
                   |          ^^^^^^^

                error: Html value shown is never used
                  --> main.hop (line 11, col 7)
                10 | fn width(...rest: Params[Card]) -> Int {
                11 |   let shown = Card(...rest);
                   |       ^^^^^

                error: A function that takes Html must return Html
                  --> main.hop (line 14, col 18)
                13 | }
                14 | fn Main(measure: Fn[Html, Int]) -> Html {
                   |                  ^^^^^^^^^^^^^

                error: A function that takes Html must return Html
                  --> main.hop (line 15, col 15)
                14 | fn Main(measure: Fn[Html, Int]) -> Html {
                15 |   let size = |icon: Html| sink(icon, 1);
                   |               ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_html_used_on_some_paths_only() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card(shown: Bool, children: Html) -> Html {
                  let row = |label: String| <b>{label}</b>;
                  match shown {
                    true => <>{row("A")}{children}</>,
                    false => <></>,
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(shown: Bool, children: Html) -> Html {
                  let row = |label: String| -> Html {
                    element(
                      tag: "b",
                      attrs: [],
                      children: concat(
                        escape(label),
                      ),
                    )
                  } in match shown {
                    true => concat(
                      row("A"),
                      children,
                    ),
                    false => concat(),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_markup_outside_a_state_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn plain(names: Array[String]) -> Int {
                  let list = <ul>{for name in names { <li>{name}</li> }}</ul>;
                  let rows = for name in names { <>{name}</> };
                  0
                }
                mut fn writer() -> Tuple[] {
                  let note = <>saved</>;
                  ()
                }
                state fn Counter(names: Array[String]) -> Html {
                  let (count, set_count) = create_state({ let zero = <i></i>; 0 });
                  <>{for name in names key { let k = <b></b>; name } { <>{name}{count.to_string()}</> }}</>
                }
            "#},
            expect![[r#"
                error: Html value list is never used
                  --> main.hop (line 2, col 7)
                 1 | fn plain(names: Array[String]) -> Int {
                 2 |   let list = <ul>{for name in names { <li>{name}</li> }}</ul>;
                   |       ^^^^

                error: Html value rows is never used
                  --> main.hop (line 3, col 7)
                 2 |   let list = <ul>{for name in names { <li>{name}</li> }}</ul>;
                 3 |   let rows = for name in names { <>{name}</> };
                   |       ^^^^

                error: Html value note is never used
                  --> main.hop (line 7, col 7)
                 6 | mut fn writer() -> Tuple[] {
                 7 |   let note = <>saved</>;
                   |       ^^^^

                warning: Unused variable set_count
                  --> main.hop (line 11, col 15)
                10 | state fn Counter(names: Array[String]) -> Html {
                11 |   let (count, set_count) = create_state({ let zero = <i></i>; 0 });
                   |               ^^^^^^^^^

                error: Html value zero is never used
                  --> main.hop (line 11, col 47)
                10 | state fn Counter(names: Array[String]) -> Html {
                11 |   let (count, set_count) = create_state({ let zero = <i></i>; 0 });
                   |                                               ^^^^

                error: Html value k is never used
                  --> main.hop (line 12, col 34)
                11 |   let (count, set_count) = create_state({ let zero = <i></i>; 0 });
                12 |   <>{for name in names key { let k = <b></b>; name } { <>{name}{count.to_string()}</> }}</>
                   |                                  ^
            "#]],
        );
    }

    #[test]
    fn rejects_html_passed_to_what_computes_a_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn width(label: String) -> Int {
                  let badge = <b>{label}</b>;
                  weigh(badge, 1)
                }
                fn weigh(icon: Html, n: Int) -> Int {
                  let again = || <i>{n.to_string()}</i>;
                  count(icon, again, n)
                }
                fn count(icon: Html, mark: Fn[Html], n: Int) -> Int {
                  match n <= 0 {
                    true => 0,
                    false => count(icon, mark, n - 1) + 1,
                  }
                }
            "#},
            expect![[r#"
                error: A function that takes Html must return Html
                  --> main.hop (line 5, col 10)
                 4 | }
                 5 | fn weigh(icon: Html, n: Int) -> Int {
                   |          ^^^^

                error: A function that takes Html must return Html
                  --> main.hop (line 9, col 10)
                 8 | }
                 9 | fn count(icon: Html, mark: Fn[Html], n: Int) -> Int {
                   |          ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_markup_in_a_function_that_returns_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Card() -> Html {
                  <div></div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card() -> Html {
                  element(
                    tag: "div",
                    attrs: [],
                    children: concat(),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_markup_loops_and_calls_in_functions_and_lambdas_that_return_html() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Item(label: String) -> Html {
                  <li>{label}</li>
                }
                fn Rows(labels: Array[String], footer: Fn[String, Html]) -> Html {
                  let row = |label: String| <b>{label}</b>;
                  <ul>
                    {for label in labels { <Item label={label}/> }}
                    {row("A")}
                    {footer("B")}
                  </ul>
                }
                fn Main() -> Html {
                  <Rows labels={["A"]} footer={|label| <i>{label}</i>}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Item(label: String) -> Html {
                  element(
                    tag: "li",
                    attrs: [],
                    children: concat(
                      escape(label),
                    ),
                  )
                }

                fn Main() -> Html {
                  Rows(labels: ["A"], footer: |label: String| -> Html {
                    element(
                      tag: "i",
                      attrs: [],
                      children: concat(
                        escape(label),
                      ),
                    )
                  })
                }

                fn Rows(labels: Array[String], footer: Fn[String, Html]) -> Html {
                  let row = |label: String| -> Html {
                    element(
                      tag: "b",
                      attrs: [],
                      children: concat(
                        escape(label),
                      ),
                    )
                  } in element(
                    tag: "ul",
                    attrs: [],
                    children: concat(
                      for label in labels {
                        Item(label: label)
                      },
                      row("A"),
                      footer("B"),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_state_and_intervals_in_what_returns_html_without_the_state_modifier() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Counter() -> Html {
                  let (count, set_count) = create_state(0);
                  create_interval(1000, mut || set_count(|n| n + 1));
                  <b>{count.to_string()}</b>
                }
                fn Main() -> Html {
                  let row = || {
                    let (n, set_n) = create_state(0);
                    <i on:click={mut |_| set_n(|_| 1)}>{n.to_string()}</i>
                  };
                  let cell: Fn[Html] = || {
                    let (n, set_n) = create_state(0);
                    <i on:click={mut |_| set_n(|_| 1)}>{n.to_string()}</i>
                  };
                  <>{row()}{cell()}</>
                }
            "#},
            expect![[r#"
                error: State fn called from a non-state fn
                  --> main.hop (line 2, col 28)
                 1 | fn Counter() -> Html {
                 2 |   let (count, set_count) = create_state(0);
                   |                            ^^^^^^^^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 3, col 3)
                 2 |   let (count, set_count) = create_state(0);
                 3 |   create_interval(1000, mut || set_count(|n| n + 1));
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: This statement has no effect here
                  --> main.hop (line 3, col 3)
                 2 |   let (count, set_count) = create_state(0);
                 3 |   create_interval(1000, mut || set_count(|n| n + 1));
                   |   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 3, col 25)
                 2 |   let (count, set_count) = create_state(0);
                 3 |   create_interval(1000, mut || set_count(|n| n + 1));
                   |                         ^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 8, col 22)
                 7 |   let row = || {
                 8 |     let (n, set_n) = create_state(0);
                   |                      ^^^^^^^^^^^^^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 9, col 18)
                 8 |     let (n, set_n) = create_state(0);
                 9 |     <i on:click={mut |_| set_n(|_| 1)}>{n.to_string()}</i>
                   |                  ^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 12, col 22)
                11 |   let cell: Fn[Html] = || {
                12 |     let (n, set_n) = create_state(0);
                   |                      ^^^^^^^^^^^^^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 13, col 18)
                12 |     let (n, set_n) = create_state(0);
                13 |     <i on:click={mut |_| set_n(|_| 1)}>{n.to_string()}</i>
                   |                  ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_reading_a_state_fn_in_a_function_that_returns_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Counter(start: Int) -> Html {
                  let (count, set_count) = create_state(start);
                  <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                }
                state fn use_count() -> Int {
                  let (count, set_count) = create_state(0);
                  create_interval(1000, mut || set_count(|n| n + 1));
                  count
                }
                fn Board(rows: StateFn[Int, Html], count: StateFn[Int]) -> Html {
                  let row = || <Counter start={3}/>;
                  <>
                    <Counter start={1}/>
                    {rows(2)}
                    {row()}
                    {use_count().to_string()}
                    {count().to_string()}
                  </>
                }
            "#},
            expect![[r#"
                error: State fn called from a non-state fn
                  --> main.hop (line 16, col 6)
                15 |     {row()}
                16 |     {use_count().to_string()}
                   |      ^^^^^^^^^^^

                error: State fn called from a non-state fn
                  --> main.hop (line 17, col 6)
                16 |     {use_count().to_string()}
                17 |     {count().to_string()}
                   |      ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_calls_of_what_returns_html_outside_what_returns_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Badge(label: String) -> Html {
                  <b>{label}</b>
                }
                fn width(row: Fn[String, Html]) -> Int {
                  let badge = Badge("A");
                  let cell = row("B");
                  let count = || { let inner = Badge("C"); 1 };
                  count()
                }
                mut fn press() -> Tuple[] {
                  let badge = Badge("A");
                  ()
                }
                state fn Main(items: Array[Int]) -> Html {
                  let (a, set_a) = create_state({ let badge = Badge("A"); 0 });
                  <b on:click={mut |_| set_a(|n| n + 1)}>
                    {for item in items key { let badge = Badge("A"); item } { <i>{a.to_string()}</i> }}
                  </b>
                }
            "#},
            expect![[r#"
                error: Html value badge is never used
                  --> main.hop (line 5, col 7)
                 4 | fn width(row: Fn[String, Html]) -> Int {
                 5 |   let badge = Badge("A");
                   |       ^^^^^

                error: Html value cell is never used
                  --> main.hop (line 6, col 7)
                 5 |   let badge = Badge("A");
                 6 |   let cell = row("B");
                   |       ^^^^

                error: Html value inner is never used
                  --> main.hop (line 7, col 24)
                 6 |   let cell = row("B");
                 7 |   let count = || { let inner = Badge("C"); 1 };
                   |                        ^^^^^

                error: Html value badge is never used
                  --> main.hop (line 11, col 7)
                10 | mut fn press() -> Tuple[] {
                11 |   let badge = Badge("A");
                   |       ^^^^^

                error: Html value badge is never used
                  --> main.hop (line 15, col 39)
                14 | state fn Main(items: Array[Int]) -> Html {
                15 |   let (a, set_a) = create_state({ let badge = Badge("A"); 0 });
                   |                                       ^^^^^

                error: Html value badge is never used
                  --> main.hop (line 17, col 34)
                16 |   <b on:click={mut |_| set_a(|n| n + 1)}>
                17 |     {for item in items key { let badge = Badge("A"); item } { <i>{a.to_string()}</i> }}
                   |                                  ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_page_whose_body_has_the_state_modifier() {
        accept(
            indoc! {r#"
                -- main.hop --
                page Home() {
                  fn head() -> Html {
                    <title text="A"/>
                  }
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0);
                    <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                page Home() {
                  fn head() -> Html {
                    element(
                      tag: "title",
                      attrs: [
                        text: escape("A"),
                      ],
                      children: concat(),
                    )
                  }
                  state fn body() -> Html {
                    let (count, set_count) = create_state(0) in element(
                      tag: "button",
                      attrs: [
                        on:click: mut |_: PointerEvent| -> Tuple[] {
                          set_count(|n: Int| -> Int {
                            add(n, 1)
                          })
                        },
                      ],
                      children: concat(
                        escape(count.to_string()),
                      ),
                    )
                  }
                }
            "#]],
        );
    }

    #[test]
    fn rejects_state_in_a_page_body_without_the_state_modifier() {
        reject(
            indoc! {r#"
                -- main.hop --
                page Home() {
                  fn body() -> Html {
                    let (count, set_count) = create_state(0);
                    <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                  }
                }
            "#},
            expect![[r#"
                error: State fn called from a non-state fn
                  --> main.hop (line 3, col 30)
                2 |   fn body() -> Html {
                3 |     let (count, set_count) = create_state(0);
                  |                              ^^^^^^^^^^^^^^^

                error: A mut lambda can only be constructed inside a state fn
                  --> main.hop (line 4, col 23)
                3 |     let (count, set_count) = create_state(0);
                4 |     <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                  |                       ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_of_markup_without_state_modifier_where_a_state_fn_is_expected() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Rows(row: StateFn[String, Html]) -> Html {
                  row("a")
                }
                fn Main() -> Html {
                  <Rows row={|label| <li>{label}</li>}/>
                }
            "#},
            expect![[r#"
                error: Expected StateFn[String, Html] got Fn[String, Html]
                  --> main.hop (line 5, col 14)
                4 | fn Main() -> Html {
                5 |   <Rows row={|label| <li>{label}</li>}/>
                  |              ^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_lambda_without_state_modifier_where_a_state_fn_is_expected() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Wrap(wrap: StateFn[Html, Html]) -> Html {
                  wrap(<b></b>)
                }
                fn Main() -> Html {
                  <Wrap wrap={|content| content}/>
                }
            "#},
            expect![[r#"
                error: Expected StateFn[Html, Html] got Fn[Html, Html]
                  --> main.hop (line 5, col 15)
                4 | fn Main() -> Html {
                5 |   <Wrap wrap={|content| content}/>
                  |               ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_function_without_state_modifier_that_returns_the_html_it_takes() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn pass(content: Html) -> Html {
                  content
                }
                fn Main() -> Html {
                  let wrap = |content: Html| pass(content);
                  wrap(<b></b>)
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let wrap = |content: Html| -> Html {
                    pass(content: content)
                  } in wrap(element(
                    tag: "b",
                    attrs: [],
                    children: concat(),
                  ))
                }

                fn pass(content: Html) -> Html {
                  content
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_what_renders_html_outside_a_state_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Badge(label: String) -> Html {
                  <b>{label}</b>
                }
                fn plain(row: StateFn[String, Html]) -> Int {
                  let badge = Badge("a");
                  let cell = row("b");
                  0
                }
            "#},
            expect![[r#"
                error: Html value badge is never used
                  --> main.hop (line 5, col 7)
                4 | fn plain(row: StateFn[String, Html]) -> Int {
                5 |   let badge = Badge("a");
                  |       ^^^^^

                error: Html value cell is never used
                  --> main.hop (line 6, col 7)
                5 |   let badge = Badge("a");
                6 |   let cell = row("b");
                  |       ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_states_intervals_and_state_fn_calls_in_the_initial_value_of_a_state() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn first() -> Int {
                  let (value, set_value) = create_state(1);
                  create_interval(1000, mut || set_value(|curr| curr + 1));
                  value
                }
                state fn Main() -> Html {
                  let (count, set_count) = create_state({
                    let (inner, set_inner) = create_state(first());
                    create_interval(1000, mut || set_inner(|curr| curr + 1));
                    inner * 10
                  });
                  <button on:click={mut |_| set_count(|curr| curr + 1)}>{count.to_string()}</button>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (count, set_count) = create_state(let (inner, set_inner) = create_state(first()) in create_interval(1000, mut || -> Tuple[] {
                    set_inner(|curr: Int| -> Int {
                      add(curr, 1)
                    })
                  }); mul(inner, 10)) in element(
                    tag: "button",
                    attrs: [
                      on:click: mut |_: PointerEvent| -> Tuple[] {
                        set_count(|curr: Int| -> Int {
                          add(curr, 1)
                        })
                      },
                    ],
                    children: concat(
                      escape(count.to_string()),
                    ),
                  )
                }

                state fn first() -> Int {
                  let (value, set_value) = create_state(1) in create_interval(1000, mut || -> Tuple[] {
                    set_value(|curr: Int| -> Int {
                      add(curr, 1)
                    })
                  }); value
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_that_is_not_taken_apart_where_it_is_written() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let pair = create_state(0);
                  let (count, set_count) = pair;
                  <button on:click={mut |_| set_count(|n| n + 1)}>{count.to_string()}</button>
                }
                state fn counter(start: Int) -> Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] {
                  create_state(start)
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let pair = create_state(0) in let (count, set_count) = pair in element(
                    tag: "button",
                    attrs: [
                      on:click: mut |_: PointerEvent| -> Tuple[] {
                        set_count(|n: Int| -> Int {
                          add(n, 1)
                        })
                      },
                    ],
                    children: concat(
                      escape(count.to_string()),
                    ),
                  )
                }

                state fn counter(start: Int) -> Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] {
                  create_state(start)
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_that_is_not_taken_apart_outside_what_renders() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn counter() -> Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] {
                  create_state(0)
                }
            "#},
            expect![[r#"
                error: State fn called from a non-state fn
                  --> main.hop (line 2, col 3)
                1 | fn counter() -> Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] {
                2 |   create_state(0)
                  |   ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_let_that_takes_a_tuple_apart() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Counter() -> Html {
                  let (a, b) = (1, 2);
                  <p>{a.to_string()}{b.to_string()}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Counter() -> Html {
                  let (a, b) = (1, 2) in element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(a.to_string()),
                      escape(b.to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_let_that_takes_nested_tuples_and_records_apart() {
        accept(
            indoc! {r#"
                -- main.hop --
                record User { name: String, age: Int }
                fn Card(user: User) -> Html {
                  let (User {name: n, age: _}, (count, _)): Tuple[User, Tuple[Int, Bool]] = (user, (1, true));
                  <p>{n}{count.to_string()}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Card(user: User) -> Html {
                  let (User {name: n, age: _}, (count, _)) = (user, (1, true)) in element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(n),
                      escape(count.to_string()),
                    ),
                  )
                }

                -- type registry --
                record User {
                  name: String,
                  age: Int,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_state_whose_setter_is_not_bound() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (count, _) = create_state(0);
                  <p>{count.to_string()}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (count, _) = create_state(0) in element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(count.to_string()),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_let_pattern_that_does_not_match_every_value() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card(name: Option[String]) -> Html {
                  let Some(n) = name;
                  <p>{n}</p>
                }
                fn Flag() -> Html {
                  let (true, n) = (true, 1);
                  <p>{n.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: A let pattern must match every value
                  --> main.hop (line 2, col 7)
                1 | fn Card(name: Option[String]) -> Html {
                2 |   let Some(n) = name;
                  |       ^^^^^^^

                error: A let pattern must match every value
                  --> main.hop (line 6, col 8)
                5 | fn Flag() -> Html {
                6 |   let (true, n) = (true, 1);
                  |        ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_let_that_binds_nothing() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card() -> Html {
                  let _ = 1;
                  <p>x</p>
                }
                fn Pair() -> Html {
                  let (_, _) = (1, 2);
                  <p>x</p>
                }
                state fn first() -> Int {
                  let (_, _) = create_state(0);
                  1
                }
            "#},
            expect![[r#"
                error: A let must bind a name
                  --> main.hop (line 2, col 7)
                 1 | fn Card() -> Html {
                 2 |   let _ = 1;
                   |       ^

                error: A let must bind a name
                  --> main.hop (line 6, col 7)
                 5 | fn Pair() -> Html {
                 6 |   let (_, _) = (1, 2);
                   |       ^^^^^^

                error: A let must bind a name
                  --> main.hop (line 10, col 7)
                 9 | state fn first() -> Int {
                10 |   let (_, _) = create_state(0);
                   |       ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_let_pattern_that_takes_apart_a_value_that_is_not_data() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card() -> Html {
                  let (a, b) = <p>x</p>;
                  <p>{a}{b}</p>
                }
            "#},
            expect![[r#"
                error: Pattern does not match type Html
                  --> main.hop (line 2, col 7)
                1 | fn Card() -> Html {
                2 |   let (a, b) = <p>x</p>;
                  |       ^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_let_pattern_that_binds_a_name_twice_or_does_not_use_it() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card() -> Html {
                  let (a, a) = (1, 2);
                  <p>{a.to_string()}</p>
                }
                fn Pair() -> Html {
                  let (a, b) = (1, 2);
                  <p>{a.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Variable a is bound more than once in the pattern
                  --> main.hop (line 2, col 11)
                1 | fn Card() -> Html {
                2 |   let (a, a) = (1, 2);
                  |           ^

                warning: Unused variable b
                  --> main.hop (line 6, col 11)
                5 | fn Pair() -> Html {
                6 |   let (a, b) = (1, 2);
                  |           ^
            "#]],
        );
    }

    #[test]
    fn rejects_a_let_pattern_whose_value_has_another_type_than_declared() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Card() -> Html {
                  let (a, b): Tuple[Int, Int] = (1, "two");
                  <p>{a.to_string()}{b.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Expected Tuple[Int, Int] got Tuple[Int, String]
                  --> main.hop (line 2, col 33)
                1 | fn Card() -> Html {
                2 |   let (a, b): Tuple[Int, Int] = (1, "two");
                  |                                 ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_without_exactly_one_argument() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (count, set_count) = create_state(0, 1);
                  <p>{count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Function create_state expects 1 argument(s), got 2
                  --> main.hop (line 2, col 28)
                1 | state fn Counter() -> Html {
                2 |   let (count, set_count) = create_state(0, 1);
                  |                            ^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_of_html() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (shown, set_shown) = create_state(<p>x</p>);
                  <button on:click={mut |_| set_shown(|old| old)}>{shown}</button>
                }
            "#},
            expect![[r#"
                error: Expected T got Html
                  --> main.hop (line 2, col 41)
                1 | state fn Counter() -> Html {
                2 |   let (shown, set_shown) = create_state(<p>x</p>);
                  |                                         ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_state_whose_names_are_the_same() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Counter() -> Html {
                  let (count, count) = create_state(0);
                  <p>{count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Variable count is bound more than once in the pattern
                  --> main.hop (line 2, col 15)
                1 | state fn Counter() -> Html {
                2 |   let (count, count) = create_state(0);
                  |               ^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_assertions_in_a_test_fn() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn double(x: Int) -> Int {
                  x * 2
                }

                test fn is_even(x: Int) -> Tuple[] {
                  assert_eq!(double(x), x + x)
                }

                test fn doubles() -> Tuple[] {
                  let four = double(2);
                  assert!(four > 3);
                  assert_eq!([four], []);
                  is_even(four);
                  match four > 3 {
                    true => assert_eq!(four, 4),
                    false => is_even(1),
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn double(x: Int) -> Int {
                  mul(x, 2)
                }

                test fn doubles() -> Tuple[] {
                  let four = double(x: 2) in assert!(gt(four, 3)); assert_eq!([four], []); is_even(x: four); match gt(four, 3) {
                    true => assert_eq!(four, 4),
                    false => is_even(x: 1),
                  }
                }

                test fn is_even(x: Int) -> Tuple[] {
                  assert_eq!(double(x: x), add(x, x))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_test_fn_that_does_not_return_the_empty_tuple() {
        reject(
            indoc! {r#"
                -- main.hop --
                test fn holds() -> Bool {
                  true
                }
            "#},
            expect![[r#"
                error: A test fn must return Tuple[]
                  --> main.hop (line 1, col 20)
                1 | test fn holds() -> Bool {
                  |                    ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_assertion_outside_a_test_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn check(x: Int) -> Tuple[] {
                  assert!(x > 0)
                }

                mut fn press(x: Int) -> Tuple[] {
                  assert_eq!(x, 1)
                }

                test fn applies() -> Tuple[] {
                  let positive = |x: Int| assert!(x > 0);
                  positive(1)
                }
            "#},
            expect![[r#"
                error: assert! needs a test fn
                  --> main.hop (line 2, col 3)
                 1 | fn check(x: Int) -> Tuple[] {
                 2 |   assert!(x > 0)
                   |   ^^^^^^^

                error: assert_eq! needs a test fn
                  --> main.hop (line 6, col 3)
                 5 | mut fn press(x: Int) -> Tuple[] {
                 6 |   assert_eq!(x, 1)
                   |   ^^^^^^^^^^

                error: assert! needs a test fn
                  --> main.hop (line 10, col 27)
                 9 | test fn applies() -> Tuple[] {
                10 |   let positive = |x: Int| assert!(x > 0);
                   |                           ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_a_test_fn_from_outside_a_test_fn() {
        reject(
            indoc! {r#"
                -- checks.hop --
                pub test fn is_positive(x: Int) -> Tuple[] {
                  assert!(x > 0)
                }

                -- main.hop --
                import checks::is_positive

                fn run() -> Tuple[] {
                  is_positive(1)
                }

                mut fn press() -> Tuple[] {
                  is_positive(1)
                }

                test fn holds() -> Tuple[] {
                  is_positive(1)
                }
            "#},
            expect![[r#"
                error: Call to a test fn from outside a test fn
                  --> main.hop (line 4, col 3)
                 3 | fn run() -> Tuple[] {
                 4 |   is_positive(1)
                   |   ^^^^^^^^^^^^^^

                error: Call to a test fn from outside a test fn
                  --> main.hop (line 8, col 3)
                 7 | mut fn press() -> Tuple[] {
                 8 |   is_positive(1)
                   |   ^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_assertions_with_the_wrong_number_of_arguments() {
        reject(
            indoc! {r#"
                -- main.hop --
                test fn counts() -> Tuple[] {
                  assert!();
                  assert!(true, false);
                  assert_eq!(1);
                  assert_eq!(1, 2, 3)
                }
            "#},
            expect![[r#"
                error: assert! takes exactly one argument, got 0
                  --> main.hop (line 2, col 3)
                1 | test fn counts() -> Tuple[] {
                2 |   assert!();
                  |   ^^^^^^^^^

                error: assert! takes exactly one argument, got 2
                  --> main.hop (line 3, col 3)
                2 |   assert!();
                3 |   assert!(true, false);
                  |   ^^^^^^^^^^^^^^^^^^^^

                error: assert_eq! takes exactly two arguments, got 1
                  --> main.hop (line 4, col 3)
                3 |   assert!(true, false);
                4 |   assert_eq!(1);
                  |   ^^^^^^^^^^^^^

                error: assert_eq! takes exactly two arguments, got 3
                  --> main.hop (line 5, col 3)
                4 |   assert_eq!(1);
                5 |   assert_eq!(1, 2, 3)
                  |   ^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_assertions_whose_arguments_have_the_wrong_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  price: Float,
                }

                test fn compares() -> Tuple[] {
                  assert!(1);
                  assert_eq!(1, "1");
                  assert_eq!(|x: Int| x, |x: Int| x);
                  assert_eq!(1.5, 1.5);
                  assert_eq!(Item {price: 1.5}, Item {price: 1.5})
                }
            "#},
            expect![[r#"
                error: Expected Bool got Int
                  --> main.hop (line 6, col 11)
                 5 | test fn compares() -> Tuple[] {
                 6 |   assert!(1);
                   |           ^

                error: Expected Int got String
                  --> main.hop (line 7, col 17)
                 6 |   assert!(1);
                 7 |   assert_eq!(1, "1");
                   |                 ^^^

                error: Type Fn[Int, Int] can not be compared for equality
                  --> main.hop (line 8, col 14)
                 7 |   assert_eq!(1, "1");
                 8 |   assert_eq!(|x: Int| x, |x: Int| x);
                   |              ^^^^^^^^^^

                error: Type Float can not be compared for equality
                  --> main.hop (line 9, col 14)
                 8 |   assert_eq!(|x: Int| x, |x: Int| x);
                 9 |   assert_eq!(1.5, 1.5);
                   |              ^^^

                error: Type Item can not be compared for equality, as Item.price holds a Float
                  --> main.hop (line 10, col 14)
                 9 |   assert_eq!(1.5, 1.5);
                10 |   assert_eq!(Item {price: 1.5}, Item {price: 1.5})
                   |              ^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_what_renders_and_what_mutates_in_a_test_fn() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Badge(label: String) -> Html {
                  <span>{label}</span>
                }

                state fn use_count() -> Int {
                  let (count, _) = create_state(0);
                  count
                }

                mut fn press() -> Tuple[] {
                  ()
                }

                test fn renders() -> Tuple[] {
                  let (count, _) = create_state(0);
                  assert_eq!(count, use_count());
                  press();
                  assert_eq!(<Badge label="A"/>, <span>A</span>)
                }
            "#},
            expect![[r#"
                error: State fn called from a test fn
                  --> main.hop (line 15, col 20)
                14 | test fn renders() -> Tuple[] {
                15 |   let (count, _) = create_state(0);
                   |                    ^^^^^^^^^^^^^^^

                error: State fn called from a test fn
                  --> main.hop (line 16, col 21)
                15 |   let (count, _) = create_state(0);
                16 |   assert_eq!(count, use_count());
                   |                     ^^^^^^^^^^^

                error: Call to a mut fn from a non-mut fn
                  --> main.hop (line 17, col 3)
                16 |   assert_eq!(count, use_count());
                17 |   press();
                   |   ^^^^^^^

                error: Type Html can not be compared for equality
                  --> main.hop (line 18, col 14)
                17 |   press();
                18 |   assert_eq!(<Badge label="A"/>, <span>A</span>)
                   |              ^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_associated_functions_on_a_record_and_an_enum() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                enum Shade {
                  Light,
                  Dark,
                }

                impl Counter {
                  pub fn new() -> Counter {
                    Counter::starting_at(0)
                  }
                  fn starting_at(n: Int) -> Counter {
                    Counter {count: n}
                  }
                }

                impl Shade {
                  fn flipped(shade: Shade) -> Shade {
                    match shade {
                      Shade::Light => Shade::Dark,
                      Shade::Dark => Shade::Light,
                    }
                  }
                }

                fn Main() -> Html {
                  let shade = match Shade::flipped(Shade::Light) {
                    Shade::Light => "light",
                    Shade::Dark => "dark",
                  };
                  <p>{format!("{} {}", Counter::new().count, shade)}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let shade = match Shade::flipped(shade: Shade::Light) {
                    Shade::Light => "light",
                    Shade::Dark => "dark",
                  } in element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(string_concat(Counter::new().count.to_string(), " ", shade)),
                    ),
                  )
                }

                fn Counter::new() -> Counter {
                  Counter::starting_at(n: 0)
                }

                fn Counter::starting_at(n: Int) -> Counter {
                  Counter {count: n}
                }

                fn Shade::flipped(shade: Shade) -> Shade {
                  match shade {
                    Shade::Light => Shade::Dark,
                    Shade::Dark => Shade::Light,
                  }
                }

                -- type registry --
                record Counter {
                  count: Int,
                }

                enum Shade {
                  Light,
                  Dark,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_an_associated_function_named_like_a_module_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: new()}
                  }
                }

                fn new() -> Int {
                  1
                }

                fn Main() -> Html {
                  <p>{Counter::new().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(Counter::new().count.to_string()),
                    ),
                  )
                }

                fn new() -> Int {
                  1
                }

                fn Counter::new() -> Counter {
                  Counter {count: new()}
                }

                -- type registry --
                record Counter {
                  count: Int,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_associated_functions_with_named_arguments_and_modifiers() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn starting_at(n: Int, step?: Int = 1) -> Counter {
                    Counter {count: n + step}
                  }
                  fn show(counter: Counter) -> Html {
                    <p>{counter.count.to_string()}</p>
                  }
                }

                fn Main() -> Html {
                  Counter::show(counter: Counter::starting_at(n: 2))
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  Counter::show(counter: Counter::starting_at(n: 2, step: 1))
                }

                fn Counter::show(counter: Counter) -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(counter.count.to_string()),
                    ),
                  )
                }

                fn Counter::starting_at(n: Int, step: Int) -> Counter {
                  Counter {count: add(n, step)}
                }

                -- type registry --
                record Counter {
                  count: Int,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_call_of_a_public_associated_function_of_an_imported_type() {
        accept(
            indoc! {r#"
                -- other.hop --
                pub record Counter {
                  count: Int,
                }

                impl Counter {
                  pub fn new() -> Counter {
                    Counter {count: 0}
                  }
                }

                -- main.hop --
                import other::Counter

                fn Main() -> Html {
                  <p>{Counter::new().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                -- other.hop --
                fn Counter::new() -> Counter {
                  Counter {count: 0}
                }

                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(Counter::new().count.to_string()),
                    ),
                  )
                }

                -- type registry --
                record Counter {
                  count: Int,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_a_private_associated_function_of_an_imported_type() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub record Counter {
                  count: Int,
                }

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: 0}
                  }
                }

                -- main.hop --
                import other::Counter

                fn Main() -> Html {
                  <p>{Counter::new().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Counter::new is not public
                  --> main.hop (line 4, col 16)
                3 | fn Main() -> Html {
                4 |   <p>{Counter::new().count.to_string()}</p>
                  |                ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_impl_of_an_imported_type() {
        reject(
            indoc! {r#"
                -- other.hop --
                pub record Counter {
                  count: Int,
                }

                -- main.hop --
                import other::Counter

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: 0}
                  }
                }
            "#},
            expect![[r#"
                error: Counter is declared in another module and cannot have an impl here
                  --> main.hop (line 3, col 6)
                2 | 
                3 | impl Counter {
                  |      ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_impl_of_an_undefined_type_and_of_a_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                impl Counter {
                  fn new() -> Int {
                    0
                  }
                }

                impl Main {
                  fn new() -> Int {
                    0
                  }
                }

                fn Main() -> Html {
                  <></>
                }
            "#},
            expect![[r#"
                error: Type 'Counter' is not defined
                  --> main.hop (line 1, col 6)
                 1 | impl Counter {
                   |      ^^^^^^^

                error: 'Main' is a function and cannot be used as a type
                  --> main.hop (line 7, col 6)
                 6 | 
                 7 | impl Main {
                   |      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_an_undefined_associated_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                fn Main() -> Html {
                  <p>{Counter::new().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Counter has no associated function new
                  --> main.hop (line 6, col 16)
                5 | fn Main() -> Html {
                6 |   <p>{Counter::new().count.to_string()}</p>
                  |                ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_through_an_undefined_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Main() -> Html {
                  <p>{Counter::new().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Type 'Counter' is not defined
                  --> main.hop (line 2, col 7)
                1 | fn Main() -> Html {
                2 |   <p>{Counter::new().count.to_string()}</p>
                  |       ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_associated_function_declared_twice() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: 0}
                  }
                }

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: 1}
                  }
                }

                fn Main() -> Html {
                  <p>{Counter::new().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Counter::new is already defined
                  --> main.hop (line 12, col 6)
                11 | impl Counter {
                12 |   fn new() -> Counter {
                   |      ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_mut_associated_function_called_outside_mut() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  mut fn reset() -> Counter {
                    Counter {count: 0}
                  }
                }

                fn f() -> Counter {
                  Counter::reset()
                }
            "#},
            expect![[r#"
                error: Call to a mut fn from a non-mut fn
                  --> main.hop (line 12, col 3)
                11 | fn f() -> Counter {
                12 |   Counter::reset()
                   |   ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_functions_without_a_body_outside_the_prelude() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  pub fn count(self) -> Int
                }

                fn total() -> Int

                page Test() {
                  fn body() -> Html
                }
            "#},
            expect![[r#"
                error: Function count is missing its { ... } block
                  --> main.hop (line 6, col 10)
                 5 | impl Counter {
                 6 |   pub fn count(self) -> Int
                   |          ^^^^^

                error: Function total is missing its { ... } block
                  --> main.hop (line 9, col 4)
                 8 | 
                 9 | fn total() -> Int
                   |    ^^^^^

                error: Function body is missing its { ... } block
                  --> main.hop (line 12, col 6)
                11 | page Test() {
                12 |   fn body() -> Html
                   |      ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_impl_of_a_builtin_type_outside_the_prelude() {
        reject(
            indoc! {r#"
                -- main.hop --
                impl Int {
                  fn twice(self) -> Int {
                    self * 2
                  }
                }
            "#},
            expect![[r#"
                error: Int is declared in another module and cannot have an impl here
                  --> main.hop (line 1, col 6)
                1 | impl Int {
                  |      ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_impl_of_a_type_without_a_name() {
        reject(
            indoc! {r#"
                -- main.hop --
                impl Array[Int] {
                  fn first(self) -> Int {
                    0
                  }
                }
            "#},
            expect![[r#"
                error: Array[Int] cannot have an impl
                  --> main.hop (line 1, col 6)
                1 | impl Array[Int] {
                  |      ^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_type_parameters_of_an_impl_outside_the_prelude() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                impl[T, U] Item {
                  fn label(self) -> String {
                    self.label
                  }
                }

                impl[T] Array[T] {
                  fn first(self) -> Option[T] {
                    self.get(0)
                  }
                }
            "#},
            expect![[r#"
                error: An impl cannot declare type parameters
                  --> main.hop (line 5, col 6)
                 4 | 
                 5 | impl[T, U] Item {
                   |      ^^^^

                error: An impl cannot declare type parameters
                  --> main.hop (line 11, col 6)
                10 | 
                11 | impl[T] Array[T] {
                   |      ^
            "#]],
        );
    }

    #[test]
    fn accepts_functions_and_methods_with_type_parameters() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                impl Item {
                  fn pair[U](self, other: U) -> Tuple[Item, U] {
                    (self, other)
                  }
                }

                fn swap[A, B](a: A, b: B) -> Tuple[B, A] {
                  (b, a)
                }

                fn twice[T](x: T, f: Fn[T, T]) -> T {
                  f(f(x))
                }

                fn run(item: Item) -> Tuple[Tuple[Int, Item], String, Tuple[Item, Bool]] {
                  (swap(item, 1), twice("A", |s| s), item.pair(true))
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn run(item: Item) -> Tuple[Tuple[Int, Item], String, Tuple[Item, Bool]] {
                  (swap[Item, Int](a: item, b: 1), twice[String](x: "A", f: |s: String| -> String {
                    s
                  }), Item::pair[Bool](self: item, other: true))
                }

                fn swap(a: A, b: B) -> Tuple[B, A] {
                  (b, a)
                }

                fn twice(x: T, f: Fn[T, T]) -> T {
                  f(f(x))
                }

                fn Item::pair(self: Item, other: U) -> Tuple[Item, U] {
                  (self, other)
                }

                -- type registry --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_type_parameters_in_the_body_of_a_function() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn keep[T](x: T) -> Option[T] {
                  let y: T = x;
                  let wrap = |v: T| -> Option[T] { Some(v) };
                  wrap(y)
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn keep(x: T) -> Option[T] {
                  let y = x in let wrap = |v: T| -> Option[T] {
                    Some(v)
                  } in wrap(y)
                }
            "#]],
        );
    }

    #[test]
    fn accepts_calls_between_functions_with_type_parameters_of_the_same_name() {
        accept(
            indoc! {r#"
                -- util.hop --
                pub fn inner[T](x: T) -> Array[T] {
                  [x]
                }

                pub fn outer[T](x: T) -> Array[Array[T]] {
                  inner(inner(x))
                }
                -- main.hop --
                import util::outer

                record T {
                  label: String,
                }

                fn f(t: T) -> Array[Array[T]] {
                  outer(t)
                }
            "#},
            expect![[r#"
                -- util.hop --
                fn inner(x: T) -> Array[T] {
                  [x]
                }

                fn outer(x: T) -> Array[Array[T]] {
                  inner[Array[T]](x: inner[T](x: x))
                }

                -- main.hop --
                fn f(t: T) -> Array[Array[T]] {
                  outer[T](x: t)
                }

                -- type registry --
                record T {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_storable_types_for_type_parameters_bound_to_storable() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                fn hold[T: Storable](x: T) -> T {
                  x
                }

                fn pass[U: Storable](x: U) -> Tuple[U, Array[U]] {
                  (hold(x), hold([x]))
                }

                mut fn give[T: Storable](x: T) -> T {
                  x
                }

                state fn Keep[T: Storable](initial: T, show: Fn[T, Html]) -> Html {
                  let (value, set_value) = create_state(initial);
                  let again = mut |_: PointerEvent| {
                    let next = give(value);
                    set_value(|_| next)
                  };
                  <button on:click={again}>{show(value)}</button>
                }

                state fn Main() -> Html {
                  <>
                    <Keep initial={pass(Item {label: "a"})} show={|(item, _)| <b>{item.label}</b>}/>
                    <Keep initial={hold(Some(1))} show={|n| <i>{n.unwrap_or(0).to_string()}</i>}/>
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Keep(initial: T, show: Fn[T, Html]) -> Html {
                  let (value, set_value) = create_state(initial) in let again = mut |_: PointerEvent| -> Tuple[] {
                    let next = give[T](x: value) in set_value(|_: T| -> T {
                      next
                    })
                  } in element(
                    tag: "button",
                    attrs: [
                      on:click: again,
                    ],
                    children: concat(
                      show(value),
                    ),
                  )
                }

                state fn Main() -> Html {
                  concat(
                    Keep[Tuple[Item, Array[Item]]](initial: pass[Item](x: Item {label: "a"}), show: |(item, _): Tuple[Item, Array[Item]]| -> Html {
                      element(
                        tag: "b",
                        attrs: [],
                        children: concat(
                          escape(item.label),
                        ),
                      )
                    }),
                    Keep[Option[Int]](initial: hold[Option[Int]](x: Some(1)), show: |n: Option[Int]| -> Html {
                      element(
                        tag: "i",
                        attrs: [],
                        children: concat(
                          escape(Option::unwrap_or[Int](self: n, fallback: 0).to_string()),
                        ),
                      )
                    }),
                  )
                }

                mut fn give(x: T) -> T {
                  x
                }

                fn hold(x: T) -> T {
                  x
                }

                fn pass(x: U) -> Tuple[U, Array[U]] {
                  (hold[U](x: x), hold[Array[U]](x: [x]))
                }

                -- type registry --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_types_that_are_not_storable_for_type_parameters_bound_to_storable() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Column {
                  cell: Fn[Int, Html],
                }

                fn hold[T: Storable](x: T) -> T {
                  x
                }

                fn loose[V](x: V) -> V {
                  hold(x)
                }

                state fn Keep[T](initial: T) -> Html {
                  let (value, set_value) = create_state(initial);
                  <button on:click={mut |_| set_value(|curr| curr)}>x</button>
                }

                fn with_function() -> Fn[Int, Int] {
                  hold(|n: Int| n)
                }

                fn with_record(column: Column) -> Array[Column] {
                  hold([column])
                }

                fn with_tuple() -> Tuple[Int, Fn[Int]] {
                  hold((1, || 2))
                }
            "#},
            expect![[r#"
                error: V is not Storable, which hold requires of T
                  --> main.hop (line 10, col 3)
                 9 | fn loose[V](x: V) -> V {
                10 |   hold(x)
                   |   ^^^^^^^

                error: T is not Storable, which create_state requires of T
                  --> main.hop (line 14, col 28)
                13 | state fn Keep[T](initial: T) -> Html {
                14 |   let (value, set_value) = create_state(initial);
                   |                            ^^^^^^^^^^^^^^^^^^^^^

                error: Fn[Int, Int] is not Storable, which hold requires of T
                  --> main.hop (line 19, col 3)
                18 | fn with_function() -> Fn[Int, Int] {
                19 |   hold(|n: Int| n)
                   |   ^^^^^^^^^^^^^^^^

                error: Array[Column] is not Storable, which hold requires of T
                  --> main.hop (line 23, col 3)
                22 | fn with_record(column: Column) -> Array[Column] {
                23 |   hold([column])
                   |   ^^^^^^^^^^^^^^

                error: Tuple[Int, Fn[Int]] is not Storable, which hold requires of T
                  --> main.hop (line 27, col 3)
                26 | fn with_tuple() -> Tuple[Int, Fn[Int]] {
                27 |   hold((1, || 2))
                   |   ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_function_with_the_name_of_a_function_of_the_prelude() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn create_state(initial: Int) -> Int {
                  initial
                }

                fn create_interval(period: Int) -> Int
            "#},
            expect![[r#"
                error: create_state is already defined
                  --> main.hop (line 1, col 4)
                1 | fn create_state(initial: Int) -> Int {
                  |    ^^^^^^^^^^^^

                error: create_interval is already defined
                  --> main.hop (line 5, col 4)
                4 | 
                5 | fn create_interval(period: Int) -> Int
                  |    ^^^^^^^^^^^^^^^

                error: Function create_interval is missing its { ... } block
                  --> main.hop (line 5, col 4)
                4 | 
                5 | fn create_interval(period: Int) -> Int
                  |    ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_type_parameter_whose_name_is_already_defined() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                fn a[T, T](x: T) -> T {
                  x
                }

                fn b[Item](x: Item) -> Item {
                  x
                }

                fn c[PointerEvent](x: PointerEvent) -> PointerEvent {
                  x
                }
            "#},
            expect![[r#"
                error: T is already defined
                  --> main.hop (line 5, col 9)
                 4 | 
                 5 | fn a[T, T](x: T) -> T {
                   |         ^

                error: Item is already defined
                  --> main.hop (line 9, col 6)
                 8 | 
                 9 | fn b[Item](x: Item) -> Item {
                   |      ^^^^

                error: PointerEvent is already defined
                  --> main.hop (line 13, col 6)
                12 | 
                13 | fn c[PointerEvent](x: PointerEvent) -> PointerEvent {
                   |      ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_type_parameter_that_no_required_parameter_mentions() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                impl Item {
                  fn make[T](label: String) -> Item {
                    Item {label: label}
                  }
                }

                fn nothing[T]() -> Option[T] {
                  None
                }

                fn second[A, B](a: A, b: Int) -> Tuple[A, Int] {
                  (a, b)
                }
            "#},
            expect![[r#"
                error: Type parameter T must appear in the type of a required parameter
                  --> main.hop (line 6, col 11)
                 5 | impl Item {
                 6 |   fn make[T](label: String) -> Item {
                   |           ^

                error: Type parameter T must appear in the type of a required parameter
                  --> main.hop (line 11, col 12)
                10 | 
                11 | fn nothing[T]() -> Option[T] {
                   |            ^

                error: Type parameter B must appear in the type of a required parameter
                  --> main.hop (line 15, col 14)
                14 | 
                15 | fn second[A, B](a: A, b: Int) -> Tuple[A, Int] {
                   |              ^
            "#]],
        );
    }

    #[test]
    fn rejects_a_function_with_type_parameters_and_an_undefined_parameter_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn make[T](x: Missing) -> Int {
                  1
                }

                fn run() -> Int {
                  make()
                }
            "#},
            expect![[r#"
                error: Type 'Missing' is not defined
                  --> main.hop (line 1, col 15)
                1 | fn make[T](x: Missing) -> Int {
                  |               ^^^^^^^

                error: Function make is not defined
                  --> main.hop (line 6, col 3)
                5 | fn run() -> Int {
                6 |   make()
                  |   ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_fallback_of_a_parameter_with_a_type_parameter_in_its_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn count[T](x: T, items?: Array[T] = []) -> Int {
                  items.append(x).len()
                }
            "#},
            expect![[r#"
                error: Parameter 'items' has a type parameter in its type and cannot have a fallback value
                  --> main.hop (line 1, col 38)
                1 | fn count[T](x: T, items?: Array[T] = []) -> Int {
                  |                                      ^^
            "#]],
        );
    }

    #[test]
    fn rejects_operations_on_a_value_of_a_type_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn eq[T](a: T, b: T) -> Bool {
                  a == b
                }

                fn lt[T](a: T, b: T) -> Bool {
                  a < b
                }

                fn add[T](a: T, b: T) -> T {
                  a + b
                }

                fn len[T](a: T) -> Int {
                  a.len()
                }

                fn branch[T](a: T) -> Int {
                  match a {
                    _ => 1,
                  }
                }

                fn make[T](a: T) -> Tuple[T, T] {
                  (a, T {label: "A"})
                }

                fn call[T](a: T) -> T {
                  T::copy(a)
                }

                fn Show[T](a: T) -> Html {
                  <p>{a}</p>
                }

                state fn Keep[T](a: T) -> Html {
                  let (kept, _) = create_state(a);
                  <p>{kept}</p>
                }
            "#},
            expect![[r#"
                error: Type T can not be compared for equality
                  --> main.hop (line 2, col 3)
                 1 | fn eq[T](a: T, b: T) -> Bool {
                 2 |   a == b
                   |   ^

                error: Type T is not comparable
                  --> main.hop (line 6, col 3)
                 5 | fn lt[T](a: T, b: T) -> Bool {
                 6 |   a < b
                   |   ^

                error: Cannot add values of incompatible types: T + T
                  --> main.hop (line 10, col 3)
                 9 | fn add[T](a: T, b: T) -> T {
                10 |   a + b
                   |   ^^^^^

                error: Method 'len' is not available on type T
                  --> main.hop (line 14, col 5)
                13 | fn len[T](a: T) -> Int {
                14 |   a.len()
                   |     ^^^

                error: Match is not implemented for type T
                  --> main.hop (line 18, col 9)
                17 | fn branch[T](a: T) -> Int {
                18 |   match a {
                   |         ^

                error: Type 'T' is not defined
                  --> main.hop (line 24, col 7)
                23 | fn make[T](a: T) -> Tuple[T, T] {
                24 |   (a, T {label: "A"})
                   |       ^

                warning: Unused variable a
                  --> main.hop (line 27, col 12)
                26 | 
                27 | fn call[T](a: T) -> T {
                   |            ^

                error: T is a type parameter and has no associated functions
                  --> main.hop (line 28, col 3)
                27 | fn call[T](a: T) -> T {
                28 |   T::copy(a)
                   |   ^

                error: Expected String or Html got T
                  --> main.hop (line 32, col 7)
                31 | fn Show[T](a: T) -> Html {
                32 |   <p>{a}</p>
                   |       ^

                error: T is not Storable, which create_state requires of T
                  --> main.hop (line 36, col 19)
                35 | state fn Keep[T](a: T) -> Html {
                36 |   let (kept, _) = create_state(a);
                   |                   ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_recursion_that_grows_a_type_argument() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn depth[T](x: T, n: Int) -> Int {
                  match n > 0 {
                    true => depth([x], n - 1),
                    false => 0,
                  }
                }

                fn a[T](x: T, n: Int) -> Int {
                  match n > 0 {
                    true => b((x, x), n - 1),
                    false => 0,
                  }
                }

                fn b[T](x: T, n: Int) -> Int {
                  a(x, n)
                }
            "#},
            expect![[r#"
                error: depth is called with Array[T] for its type parameter T in a recursion, so the type would grow without end
                  --> main.hop (line 3, col 13)
                 2 |   match n > 0 {
                 3 |     true => depth([x], n - 1),
                   |             ^^^^^^^^^^^^^^^^^

                error: b is called with Tuple[T, T] for its type parameter T in a recursion, so the type would grow without end
                  --> main.hop (line 10, col 13)
                 9 |   match n > 0 {
                10 |     true => b((x, x), n - 1),
                   |             ^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_recursion_that_does_not_grow_a_type_argument() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn count[T](x: T, n: Int) -> Int {
                  match n > 0 {
                    true => 1 + count(x, n - 1),
                    false => 0,
                  }
                }

                fn flip[A, B](a: A, b: B, n: Int) -> Int {
                  match n > 0 {
                    true => flip(b, a, n - 1),
                    false => 0,
                  }
                }

                fn reset[T](x: T, n: Int) -> Int {
                  match n > 0 {
                    true => reset([n], n - 1) + nest(x),
                    false => 0,
                  }
                }

                fn nest[T](x: T) -> Int {
                  size([x])
                }

                fn size[T](x: Array[T]) -> Int {
                  x.len()
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn count(x: T, n: Int) -> Int {
                  match gt(n, 0) {
                    true => add(1, count[T](x: x, n: sub(n, 1))),
                    false => 0,
                  }
                }

                fn flip(a: A, b: B, n: Int) -> Int {
                  match gt(n, 0) {
                    true => flip[B, A](a: b, b: a, n: sub(n, 1)),
                    false => 0,
                  }
                }

                fn nest(x: T) -> Int {
                  size[T](x: [x])
                }

                fn reset(x: T, n: Int) -> Int {
                  match gt(n, 0) {
                    true => add(reset[Array[Int]](x: [n], n: sub(n, 1)), nest[T](x: x)),
                    false => 0,
                  }
                }

                fn size(x: Array[T]) -> Int {
                  x.len()
                }
            "#]],
        );
    }

    #[test]
    fn accepts_arguments_that_wait_for_other_arguments_to_bind_their_type() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn apply[T, U](f: Fn[T, U], x: T) -> U {
                  f(x)
                }

                fn either[T](x: Option[T], y: Option[T]) -> Option[T] {
                  match x {
                    Some(v) => Some(v),
                    None => y,
                  }
                }

                fn pick[T](items: Array[T], fallback: T) -> T {
                  items.get(0).unwrap_or(fallback)
                }

                fn compose[A, B, C](f: Fn[A, B], g: Fn[B, C]) -> Fn[A, C] {
                  |x| g(f(x))
                }

                fn extend[T](x: Option[Array[T]], y: T) -> Array[T] {
                  match x {
                    Some(items) => items.concat([y]),
                    None => [y],
                  }
                }

                fn run() -> Tuple[Int, Option[Int], String, Fn[Int, String], Array[Int]] {
                  (
                    apply(|x| x + 1, 1),
                    either(None, Some(1)),
                    pick([], "B"),
                    compose(g: |y| y.to_string(), f: |x: Int| x + 1),
                    extend(Some([]), 1),
                  )
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn apply(f: Fn[T, U], x: T) -> U {
                  f(x)
                }

                fn compose(f: Fn[A, B], g: Fn[B, C]) -> Fn[A, C] {
                  |x: A| -> C {
                    g(f(x))
                  }
                }

                fn either(x: Option[T], y: Option[T]) -> Option[T] {
                  match x {
                    Some(v) => Some(v),
                    None => y,
                  }
                }

                fn extend(x: Option[Array[T]], y: T) -> Array[T] {
                  match x {
                    Some(items) => items.concat([y]),
                    None => [y],
                  }
                }

                fn pick(items: Array[T], fallback: T) -> T {
                  Option::unwrap_or[T](self: items.get(0), fallback: fallback)
                }

                fn run() -> Tuple[Int, Option[Int], String, Fn[Int, String], Array[Int]] {
                  (apply[Int, Int](f: |x: Int| -> Int {
                    add(x, 1)
                  }, x: 1), either[Int](x: None, y: Some(1)), pick[String](items: [], fallback: "B"), compose[Int, Int, String](f: |x: Int| -> Int {
                    add(x, 1)
                  }, g: |y: Int| -> String {
                    y.to_string()
                  }), extend[Int](x: Some([]), y: 1))
                }
            "#]],
        );
    }

    #[test]
    fn rejects_arguments_whose_type_no_other_argument_binds() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn either[T](x: Option[T], y: Option[T]) -> Option[T] {
                  match x {
                    Some(v) => Some(v),
                    None => y,
                  }
                }

                fn call[T](f: Fn[T, T], g: Fn[T, T]) -> Fn[T, T] {
                  |x| g(f(x))
                }

                fn run() -> Tuple[Option[Int], Fn[Int, Int]] {
                  (either(None, None), call(|x| x, |y| y))
                }
            "#},
            expect![[r#"
                error: Cannot infer type of None
                  --> main.hop (line 13, col 11)
                12 | fn run() -> Tuple[Option[Int], Fn[Int, Int]] {
                13 |   (either(None, None), call(|x| x, |y| y))
                   |           ^^^^

                error: Cannot infer type of None
                  --> main.hop (line 13, col 17)
                12 | fn run() -> Tuple[Option[Int], Fn[Int, Int]] {
                13 |   (either(None, None), call(|x| x, |y| y))
                   |                 ^^^^

                error: The type of parameter x cannot be inferred
                  --> main.hop (line 13, col 30)
                12 | fn run() -> Tuple[Option[Int], Fn[Int, Int]] {
                13 |   (either(None, None), call(|x| x, |y| y))
                   |                              ^

                error: The type of parameter y cannot be inferred
                  --> main.hop (line 13, col 37)
                12 | fn run() -> Tuple[Option[Int], Fn[Int, Int]] {
                13 |   (either(None, None), call(|x| x, |y| y))
                   |                                     ^
            "#]],
        );
    }

    #[test]
    fn rejects_params_of_a_function_with_type_parameters() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn Rows[T](items: Array[T], row: Fn[T, Html]) -> Html {
                  <ul>
                    {for item in items { <li>{row(item)}</li> }}
                  </ul>
                }

                fn Wide(...rest: Params[Rows]) -> Html {
                  <Rows ...rest/>
                }
            "#},
            expect![[r#"
                error: Params of the generic function Rows is not supported
                  --> main.hop (line 7, col 25)
                6 | 
                7 | fn Wide(...rest: Params[Rows]) -> Html {
                  |                         ^^^^

                error: Function Rows requires arguments: items, row
                  --> main.hop (line 8, col 4)
                7 | fn Wide(...rest: Params[Rows]) -> Html {
                8 |   <Rows ...rest/>
                  |    ^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_calls_of_prelude_methods_with_a_type_parameter_of_their_own() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                fn f(items: Array[Item], first: Option[Item], shout: Fn[String, String]) -> Tuple[Array[String], Array[Bool], Option[Int], Array[Array[Item]]] {
                  (
                    items.map(|item| item.label).map(shout),
                    items.map(|item| item.label.is_empty()),
                    first.map(|item| [item].len()),
                    items.map(|item| [item, item]),
                  )
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn f(items: Array[Item], first: Option[Item], shout: Fn[String, String]) -> Tuple[Array[String], Array[Bool], Option[Int], Array[Array[Item]]] {
                  (items.map(|item: Item| -> String {
                    item.label
                  }).map(shout), items.map(|item: Item| -> Bool {
                    String::is_empty(self: item.label)
                  }), first.map(|item: Item| -> Int {
                    [item].len()
                  }), items.map(|item: Item| -> Array[Item] {
                    [item, item]
                  }))
                }

                -- type registry --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_arguments_of_prelude_methods_that_do_not_fit_their_own_type_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn f(labels: Array[String], count: Option[Int]) -> Tuple[Option[String], Array[String]] {
                  (
                    count.map(|n: String| n),
                    labels.map(|label| label, 1),
                  )
                }
            "#},
            expect![[r#"
                error: Expected Fn[T, U] got Fn[String, String]
                  --> main.hop (line 3, col 15)
                2 |   (
                3 |     count.map(|n: String| n),
                  |               ^^^^^^^^^^^^^

                error: Function map expects 1 argument(s), got 2
                  --> main.hop (line 4, col 5)
                3 |     count.map(|n: String| n),
                4 |     labels.map(|label| label, 1),
                  |     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_calls_of_prelude_methods_with_a_type_parameter() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Item {
                  label: String,
                }

                fn f(items: Array[Item], count: Option[Int]) -> Tuple[Int, Option[Item], Array[Tuple[Int, Item]], Array[Item], Bool, Int] {
                  (
                    items.len(),
                    items.get(0),
                    items.enumerate(),
                    items.filter(|item| item.label == "A").concat([]),
                    items.slice(0, 1).find(|item| item.label.is_empty()).is_some(),
                    count.unwrap_or(0),
                  )
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn f(items: Array[Item], count: Option[Int]) -> Tuple[Int, Option[Item], Array[Tuple[Int, Item]], Array[Item], Bool, Int] {
                  (items.len(), items.get(0), items.enumerate(), items.filter(|item: Item| -> Bool {
                    eq(item.label, "A")
                  }).concat([]), Option::is_some[Item](self: items.slice(0, 1).find(|item: Item| -> Bool {
                    String::is_empty(self: item.label)
                  })), Option::unwrap_or[Int](self: count, fallback: 0))
                }

                -- type registry --
                record Item {
                  label: String,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_arguments_of_prelude_methods_that_do_not_fit_the_type_parameter() {
        reject(
            indoc! {r#"
                -- main.hop --
                fn f(labels: Array[String], count: Option[Int]) -> Tuple[Array[String], Int, Bool] {
                  (
                    labels.concat([1]),
                    count.unwrap_or("A"),
                    labels.any(|label| label + 1),
                  )
                }
            "#},
            expect![[r#"
                error: Expected Array[String] got Array[Int]
                  --> main.hop (line 3, col 19)
                2 |   (
                3 |     labels.concat([1]),
                  |                   ^^^

                error: Expected Int got String
                  --> main.hop (line 4, col 21)
                3 |     labels.concat([1]),
                4 |     count.unwrap_or("A"),
                  |                     ^^^

                error: Cannot add values of incompatible types: String + Int
                  --> main.hop (line 5, col 24)
                4 |     count.unwrap_or("A"),
                5 |     labels.any(|label| label + 1),
                  |                        ^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_calls_of_prelude_methods() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn f(n: Int, s: String, x: Float) -> Tuple[Bool, String, Float, Int] {
                  (s.is_empty(), n.to_string(), n.to_float(), x.to_int())
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn f(n: Int, s: String, x: Float) -> Tuple[Bool, String, Float, Int] {
                  (String::is_empty(self: s), n.to_string(), n.to_float(), x.to_int())
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_spread_in_an_associated_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn show(counter: Counter) -> Html {
                    <p ...rest>{counter.count.to_string()}</p>
                  }
                }
            "#},
            expect![[r#"
                error: Spread '...rest' does not refer to a declared rest parameter
                  --> main.hop (line 7, col 8)
                6 |   fn show(counter: Counter) -> Html {
                7 |     <p ...rest>{counter.count.to_string()}</p>
                  |        ^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_methods_on_a_record_and_an_enum() {
        accept(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                enum Shade {
                  Light,
                  Dark,
                }

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: 0}
                  }
                  fn inc(self) -> Counter {
                    Counter {count: self.count + 1}
                  }
                  fn add(self, n: Int, step?: Int = 1) -> Counter {
                    Counter {count: self.count + n * step}
                  }
                  fn twice(self) -> Counter {
                    self.inc().inc()
                  }
                }

                impl Shade {
                  fn flipped(self) -> Shade {
                    match self {
                      Shade::Light => Shade::Dark,
                      Shade::Dark => Shade::Light,
                    }
                  }
                }

                fn Main() -> Html {
                  let counter = Counter::new().twice().add(3);
                  let shade = match Shade::Light.flipped() {
                    Shade::Light => "light",
                    Shade::Dark => "dark",
                  };
                  <p>{format!("{} {}", counter.count, shade)}</p>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Main() -> Html {
                  let counter = Counter::add(self: Counter::twice(self: Counter::new()), n: 3, step: 1) in let shade = match Shade::flipped(self: Shade::Light) {
                    Shade::Light => "light",
                    Shade::Dark => "dark",
                  } in element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(string_concat(counter.count.to_string(), " ", shade)),
                    ),
                  )
                }

                fn Counter::add(self: Counter, n: Int, step: Int) -> Counter {
                  Counter {count: add(self.count, mul(n, step))}
                }

                fn Counter::inc(self: Counter) -> Counter {
                  Counter {count: add(self.count, 1)}
                }

                fn Counter::new() -> Counter {
                  Counter {count: 0}
                }

                fn Counter::twice(self: Counter) -> Counter {
                  Counter::inc(self: Counter::inc(self: self))
                }

                fn Shade::flipped(self: Shade) -> Shade {
                  match self {
                    Shade::Light => Shade::Dark,
                    Shade::Dark => Shade::Light,
                  }
                }

                -- type registry --
                record Counter {
                  count: Int,
                }

                enum Shade {
                  Light,
                  Dark,
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_method_of_a_type_the_module_does_not_import() {
        accept(
            indoc! {r#"
                -- counter.hop --
                pub record Counter {
                  count: Int,
                }

                impl Counter {
                  pub fn inc(self) -> Counter {
                    Counter {count: self.count + 1}
                  }
                }

                pub fn start() -> Counter {
                  Counter {count: 0}
                }

                -- main.hop --
                import counter::start

                fn Main() -> Html {
                  <p>{start().inc().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                -- counter.hop --
                fn start() -> Counter {
                  Counter {count: 0}
                }

                fn Counter::inc(self: Counter) -> Counter {
                  Counter {count: add(self.count, 1)}
                }

                -- main.hop --
                fn Main() -> Html {
                  element(
                    tag: "p",
                    attrs: [],
                    children: concat(
                      escape(Counter::inc(self: start()).count.to_string()),
                    ),
                  )
                }

                -- type registry --
                record Counter {
                  count: Int,
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_a_private_method_of_another_module() {
        reject(
            indoc! {r#"
                -- counter.hop --
                pub record Counter {
                  count: Int,
                }

                impl Counter {
                  fn inc(self) -> Counter {
                    Counter {count: self.count + 1}
                  }
                }

                pub fn start() -> Counter {
                  Counter {count: 0}
                }

                -- main.hop --
                import counter::start

                fn Main() -> Html {
                  <p>{start().inc().count.to_string()}</p>
                }
            "#},
            expect![[r#"
                error: Counter::inc is not public
                  --> main.hop (line 4, col 15)
                3 | fn Main() -> Html {
                4 |   <p>{start().inc().count.to_string()}</p>
                  |               ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_method_called_as_an_associated_function() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn inc(self) -> Counter {
                    Counter {count: self.count + 1}
                  }
                }

                fn f(counter: Counter) -> Counter {
                  Counter::inc(counter)
                }
            "#},
            expect![[r#"
                warning: Unused variable counter
                  --> main.hop (line 11, col 6)
                10 | 
                11 | fn f(counter: Counter) -> Counter {
                   |      ^^^^^^^

                error: Counter::inc is a method: call it on a Counter as value.inc(...)
                  --> main.hop (line 12, col 12)
                11 | fn f(counter: Counter) -> Counter {
                12 |   Counter::inc(counter)
                   |            ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_associated_function_called_as_a_method() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn new() -> Counter {
                    Counter {count: 0}
                  }
                }

                fn f(counter: Counter) -> Counter {
                  counter.new()
                }
            "#},
            expect![[r#"
                error: Counter::new is not a method: call it as Counter::new(...)
                  --> main.hop (line 12, col 11)
                11 | fn f(counter: Counter) -> Counter {
                12 |   counter.new()
                   |           ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_call_of_an_undefined_method() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                fn f(counter: Counter) -> Counter {
                  counter.dec()
                }
            "#},
            expect![[r#"
                error: Method 'dec' is not available on type Counter
                  --> main.hop (line 6, col 11)
                5 | fn f(counter: Counter) -> Counter {
                6 |   counter.dec()
                  |           ^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_method_call_with_wrong_arguments() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn add(self, n: Int) -> Counter {
                    Counter {count: self.count + n}
                  }
                }

                fn f(counter: Counter) -> Counter {
                  counter.add("one")
                }

                fn g(counter: Counter) -> Counter {
                  counter.add(1, 2)
                }

                fn h(counter: Counter) -> Counter {
                  counter.add()
                }
            "#},
            expect![[r#"
                error: Expected Int got String
                  --> main.hop (line 12, col 15)
                11 | fn f(counter: Counter) -> Counter {
                12 |   counter.add("one")
                   |               ^^^^^

                error: Function add expects 1 argument(s), got 2
                  --> main.hop (line 16, col 3)
                15 | fn g(counter: Counter) -> Counter {
                16 |   counter.add(1, 2)
                   |   ^^^^^^^^^^^^^^^^^

                error: Function add requires arguments: n
                  --> main.hop (line 20, col 3)
                19 | fn h(counter: Counter) -> Counter {
                20 |   counter.add()
                   |   ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_an_unused_self() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn zero(self) -> Int {
                    0
                  }
                }
            "#},
            expect![[r#"
                warning: Unused variable self
                  --> main.hop (line 6, col 11)
                5 | impl Counter {
                6 |   fn zero(self) -> Int {
                  |           ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_self_outside_a_method() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  fn new() -> Counter {
                    self
                  }
                }

                fn f() -> Int {
                  self.count
                }
            "#},
            expect![[r#"
                error: Undefined variable: self
                  --> main.hop (line 7, col 5)
                 6 |   fn new() -> Counter {
                 7 |     self
                   |     ^^^^

                error: Undefined variable: self
                  --> main.hop (line 12, col 3)
                11 | fn f() -> Int {
                12 |   self.count
                   |   ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_mut_method_called_outside_mut() {
        reject(
            indoc! {r#"
                -- main.hop --
                record Counter {
                  count: Int,
                }

                impl Counter {
                  mut fn saved(self) -> Counter {
                    self
                  }
                }

                fn f(counter: Counter) -> Counter {
                  counter.saved()
                }
            "#},
            expect![[r#"
                error: Call to a mut fn from a non-mut fn
                  --> main.hop (line 12, col 3)
                11 | fn f(counter: Counter) -> Counter {
                12 |   counter.saved()
                   |   ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_a_pointer_event_without_an_import() {
        accept(
            indoc! {r#"
                -- main.hop --
                mut fn pressed(event: PointerEvent) -> Tuple[] {
                  match event.shift_key {
                    true => event.prevent_default(),
                    false => event.stop_propagation(),
                  }
                }
            "#},
            expect![[r#"
                -- main.hop --
                mut fn pressed(event: PointerEvent) -> Tuple[] {
                  match event.shift_key {
                    true => PointerEvent::prevent_default(self: event),
                    false => PointerEvent::stop_propagation(self: event),
                  }
                }
            "#]],
        );
    }

    #[test]
    fn accepts_an_input_handler_and_keeps_its_event_in_state() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Field(text: String, ...rest: Omit[HtmlInputParams, "value"]) -> Html {
                  <input value={text} ...rest/>
                }
                state fn Main() -> Html {
                  let (latest, set_latest) = create_state(InputEvent {
                    data: None,
                    input_type: "",
                    is_composing: false,
                    target_value: "",
                    target_checked: false,
                  });
                  <Field text={latest.target_value} on:input={mut |event| set_latest(|_| event)}/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Field(text: String, ...rest) -> Html {
                  element(
                    tag: "input",
                    attrs: [
                      value: escape(text),
                      ...rest,
                    ],
                  )
                }

                state fn Main() -> Html {
                  let (latest, set_latest) = create_state(InputEvent {data: None, input_type: "", is_composing: false, target_value: "", target_checked: false}) in Field(text: latest.target_value, rest: [
                    on:input: mut |event: InputEvent| -> Tuple[] {
                      set_latest(|_: InputEvent| -> InputEvent {
                        event
                      })
                    },
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn accepts_an_input_that_takes_its_value_from_a_rest() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Field(...rest: HtmlInputParams) -> Html {
                  <input ...rest/>
                }
                fn Main() -> Html {
                  <Field value="A" placeholder="B"/>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Field(...rest) -> Html {
                  element(
                    tag: "input",
                    attrs: [
                      ...rest,
                    ],
                  )
                }

                fn Main() -> Html {
                  Field(rest: [
                    value: escape("A"),
                    placeholder: escape("B"),
                  ])
                }
            "#]],
        );
    }

    #[test]
    fn rejects_an_input_handler_of_another_type_or_on_another_element() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  <>
                    <input value="" on:input={mut |_: PointerEvent| ()}/>
                    <input value="" on:input={|| 1}/>
                    <button on:input={mut |_| ()}></button>
                    <div on:input={mut |_| ()}></div>
                  </>
                }
            "#},
            expect![[r#"
                error: Expected MutFn[InputEvent, Tuple[]] got MutFn[PointerEvent, Tuple[]]
                  --> main.hop (line 3, col 31)
                2 |   <>
                3 |     <input value="" on:input={mut |_: PointerEvent| ()}/>
                  |                               ^^^^^^^^^^^^^^^^^^^^^^^^

                error: Expected MutFn[InputEvent, Tuple[]] got Fn[Int]
                  --> main.hop (line 4, col 31)
                3 |     <input value="" on:input={mut |_: PointerEvent| ()}/>
                4 |     <input value="" on:input={|| 1}/>
                  |                               ^^^^

                error: <button> does not accept attribute 'on:input'
                  --> main.hop (line 5, col 13)
                4 |     <input value="" on:input={|| 1}/>
                5 |     <button on:input={mut |_| ()}></button>
                  |             ^^^^^^^^

                error: <div> does not accept attribute 'on:input'
                  --> main.hop (line 6, col 10)
                5 |     <button on:input={mut |_| ()}></button>
                6 |     <div on:input={mut |_| ()}></div>
                  |          ^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn accepts_an_input_handler_on_an_input_without_a_value() {
        accept(
            indoc! {r#"
                -- main.hop --
                fn Field(...rest: HtmlInputParams) -> Html {
                  <input ...rest/>
                }
                state fn Main() -> Html {
                  <>
                    <input/>
                    <input on:input={mut |_| ()}/>
                    <Field/>
                  </>
                }
            "#},
            expect![[r#"
                -- main.hop --
                fn Field(...rest) -> Html {
                  element(
                    tag: "input",
                    attrs: [
                      ...rest,
                    ],
                  )
                }

                state fn Main() -> Html {
                  concat(
                    element(
                      tag: "input",
                      attrs: [],
                    ),
                    element(
                      tag: "input",
                      attrs: [
                        on:input: mut |_: InputEvent| -> Tuple[] {
                          ()
                        },
                      ],
                    ),
                    Field(rest: []),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_a_keydown_handler_on_any_element_that_matches_on_the_key() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (open, set_open) = create_state(true);
                  <div on:keydown={mut |event| match event.key {
                    "Escape" => {
                      event.prevent_default();
                      set_open(|_| false)
                    },
                    _ => (),
                  }}>
                    <svg on:keydown={mut |event| event.stop_propagation()}></svg>
                    {match open {true => "open", false => "closed"}}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (open, set_open) = create_state(true) in element(
                    tag: "div",
                    attrs: [
                      on:keydown: mut |event: KeyboardEvent| -> Tuple[] {
                        match event.key {
                          "Escape" => KeyboardEvent::prevent_default(self: event); set_open(|_: Bool| -> Bool {
                            false
                          }),
                          _ => (),
                        }
                      },
                    ],
                    children: concat(
                      element(
                        tag: "svg",
                        attrs: [
                          on:keydown: mut |event: KeyboardEvent| -> Tuple[] {
                            KeyboardEvent::stop_propagation(self: event)
                          },
                        ],
                        children: concat(),
                      ),
                      escape(match open {
                        true => "open",
                        false => "closed",
                      }),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn accepts_focus_handlers_on_any_element() {
        accept(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (open, set_open) = create_state(false);
                  <div
                    on:focusin={mut |_| set_open(|_| true)}
                    on:focusout={mut |event| {
                      event.stop_propagation();
                      set_open(|_| false)
                    }}
                  >
                    <svg on:focusin={mut |_: FocusEvent| ()}></svg>
                    {match open {true => "open", false => "closed"}}
                  </div>
                }
            "#},
            expect![[r#"
                -- main.hop --
                state fn Main() -> Html {
                  let (open, set_open) = create_state(false) in element(
                    tag: "div",
                    attrs: [
                      on:focusin: mut |_: FocusEvent| -> Tuple[] {
                        set_open(|_: Bool| -> Bool {
                          true
                        })
                      },
                      on:focusout: mut |event: FocusEvent| -> Tuple[] {
                        FocusEvent::stop_propagation(self: event); set_open(|_: Bool| -> Bool {
                          false
                        })
                      },
                    ],
                    children: concat(
                      element(
                        tag: "svg",
                        attrs: [
                          on:focusin: mut |_: FocusEvent| -> Tuple[] {
                            ()
                          },
                        ],
                        children: concat(),
                      ),
                      escape(match open {
                        true => "open",
                        false => "closed",
                      }),
                    ),
                  )
                }
            "#]],
        );
    }

    #[test]
    fn rejects_a_focus_handler_of_another_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  <>
                    <div on:focusin={mut |_: PointerEvent| ()}></div>
                    <div on:focusout={|| 1}></div>
                    <div on:focusin={mut |event: FocusEvent| event.prevent_default()}></div>
                  </>
                }
            "#},
            expect![[r#"
                error: Expected MutFn[FocusEvent, Tuple[]] got MutFn[PointerEvent, Tuple[]]
                  --> main.hop (line 3, col 22)
                2 |   <>
                3 |     <div on:focusin={mut |_: PointerEvent| ()}></div>
                  |                      ^^^^^^^^^^^^^^^^^^^^^^^^

                error: Expected MutFn[FocusEvent, Tuple[]] got Fn[Int]
                  --> main.hop (line 4, col 23)
                3 |     <div on:focusin={mut |_: PointerEvent| ()}></div>
                4 |     <div on:focusout={|| 1}></div>
                  |                       ^^^^

                error: Method 'prevent_default' is not available on type FocusEvent
                  --> main.hop (line 5, col 52)
                4 |     <div on:focusout={|| 1}></div>
                5 |     <div on:focusin={mut |event: FocusEvent| event.prevent_default()}></div>
                  |                                                    ^^^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_keydown_handler_of_another_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main() -> Html {
                  <>
                    <div on:keydown={mut |_: PointerEvent| ()}></div>
                    <button on:click={mut |_: KeyboardEvent| ()}></button>
                    <input on:keydown={|| 1}/>
                  </>
                }
            "#},
            expect![[r#"
                error: Expected MutFn[KeyboardEvent, Tuple[]] got MutFn[PointerEvent, Tuple[]]
                  --> main.hop (line 3, col 22)
                2 |   <>
                3 |     <div on:keydown={mut |_: PointerEvent| ()}></div>
                  |                      ^^^^^^^^^^^^^^^^^^^^^^^^

                error: Expected MutFn[PointerEvent, Tuple[]] got MutFn[KeyboardEvent, Tuple[]]
                  --> main.hop (line 4, col 23)
                3 |     <div on:keydown={mut |_: PointerEvent| ()}></div>
                4 |     <button on:click={mut |_: KeyboardEvent| ()}></button>
                  |                       ^^^^^^^^^^^^^^^^^^^^^^^^^

                error: Expected MutFn[KeyboardEvent, Tuple[]] got Fn[Int]
                  --> main.hop (line 5, col 24)
                4 |     <button on:click={mut |_: KeyboardEvent| ()}></button>
                5 |     <input on:keydown={|| 1}/>
                  |                        ^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_record_named_keyboard_event() {
        reject(
            indoc! {r#"
                -- main.hop --
                record KeyboardEvent {
                  key: String,
                }
            "#},
            expect![[r#"
                error: KeyboardEvent is already defined
                  --> main.hop (line 1, col 8)
                1 | record KeyboardEvent {
                  |        ^^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_record_with_the_name_of_a_prelude_type() {
        reject(
            indoc! {r#"
                -- main.hop --
                record PointerEvent {
                  shift_key: Bool,
                }
            "#},
            expect![[r#"
                error: PointerEvent is already defined
                  --> main.hop (line 1, col 8)
                1 | record PointerEvent {
                  |        ^^^^^^^^^^^^
            "#]],
        );
    }

    #[test]
    fn rejects_a_pointer_event_in_a_state() {
        reject(
            indoc! {r#"
                -- main.hop --
                state fn Main(event: PointerEvent) -> Html {
                  let (latest, set_latest) = create_state(event);
                  <p>{latest.shift_key}</p>
                }
            "#},
            expect![[r#"
                error: PointerEvent is not Storable, which create_state requires of T
                  --> main.hop (line 2, col 30)
                1 | state fn Main(event: PointerEvent) -> Html {
                2 |   let (latest, set_latest) = create_state(event);
                  |                              ^^^^^^^^^^^^^^^^^^^
            "#]],
        );
    }
}
