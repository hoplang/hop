use super::context::Context;
use super::context::GenericCall;
use super::prelude::Primitive;
use super::rest_spread::check_spread;
use super::r#type::FunctionType;
use super::type_env::{FunctionSignature, ParamEntry, Row, Tail};
use super::typecheck_expr::typecheck_expr;
use super::typecheck_lambda::{typecheck_apply, typecheck_lambda};
use super::typed_expr::TypedExpr;
use super::variable_scope::{FunctionScopeEntry, ScopeEntry};
use crate::definition_link::DefinitionLink;
use crate::document::{CheapString, DocumentRange};
use crate::document_id::DocumentId;
use crate::hop::parsing::{Bound, ParsedExpr};
use crate::hop::typing::type_error::{Target, TypeError, TypeErrorKind, TypeMismatchContext};
use crate::hop::typing::{CallArg, DataType, Modifier, Type, TypeHead, TypedAttribute, TypedAttrs};
use crate::hop::uncooked_string::UncookedString;
use crate::hover_annotation::HoverAnnotation;
use crate::html::HtmlElementKind;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::collections::HashMap;

/// What a call supplies its arguments to.
pub enum Callee<'a> {
    /// A function, which takes the parameters it declares and those its rest
    /// adds.
    Function {
        owner: Option<TypeHead>,
        name: &'a FunctionName,
        /// Where the name is written, for an undefined function and the
        /// link to its declaration.
        name_range: &'a DocumentRange,
        /// Where surplus and missing arguments are reported.
        report_range: &'a DocumentRange,
        self_argument: Option<Box<TypedExpr>>,
    },
    Element {
        element: &'a HtmlElementKind,
        tag_range: &'a DocumentRange,
    },
}

/// The value supplied for a parameter or an attribute at a call site.
pub enum Argument<'a> {
    /// Written at the call site as an expression, still to be checked
    /// against the parameter.
    Expression(&'a ParsedExpr),
    /// An attribute's quoted text, cooked once its name is accepted.
    Text(&'a UncookedString, DocumentRange),
    /// An attribute written as its name alone, which is a compile error. It is
    /// kept until the parameter or attribute it names is known, so the error
    /// can show a value of the right type. The range is that of the name.
    Bare(DocumentRange),
}

/// An argument and the parameter it names.
pub struct NamedArgument<'a> {
    /// The name as written, which need not be a parameter of the callee.
    pub name: AttributeName,
    /// Where the argument was written, for the errors that concern its name.
    pub range: DocumentRange,
    pub argument: Argument<'a>,
}

/// The arguments of a call, as written.
pub enum CallArguments<'a> {
    Positional(&'a [ParsedExpr]),
    Named {
        arguments: Vec<NamedArgument<'a>>,
        /// The caller's own rest, spread into the call.
        spread: Option<(VarName, DocumentRange)>,
    },
}

/// What an argument is checked against.
enum Receiver<'a> {
    /// A field of the callee's row.
    Parameter(&'a ParamEntry),
    /// An attribute that the tail of the callee's row accepts.
    Attribute {
        name: AttributeName,
        element: &'a HtmlElementKind,
    },
}

/// Check a call of `callee` and build the typed call, or the typed element
/// when the callee is an element.
///
/// A call expression, a markup call and an element all end up here, the
/// markup call with its attributes as named arguments and its content as
/// `children`, so the three forms are checked by the same code. A named
/// argument that names no field of the callee's row is an attribute, when
/// the tail of the row accepts it.
///
/// Arguments are checked in the order they were supplied, except that an
/// argument that needs its expected type waits until the other arguments
/// bind the type parameters of that type. Returns None once anything about
/// the call failed, after reporting it.
pub fn typecheck_call(
    mut callee: Callee<'_>,
    arguments: CallArguments<'_>,
    cx: &mut Context<'_>,
) -> Option<TypedExpr> {
    let self_argument = match &mut callee {
        Callee::Function { self_argument, .. } => self_argument.take(),
        Callee::Element { .. } => None,
    };
    let function: Option<(FunctionSignature, DocumentRange)>;
    let mut primitive = None;
    let mut bindings = HashMap::new();
    let element_row;
    let (row, declared, target) = match &callee {
        Callee::Function {
            owner,
            name,
            name_range,
            report_range,
            ..
        } => {
            function = match owner {
                Some(owner) => {
                    let method_call = self_argument.is_some();
                    let Some(associated) = cx.registry.associated_function(owner, name) else {
                        cx.errors.push(TypeError::new(
                            match &self_argument {
                                Some(receiver) => TypeErrorKind::MethodNotAvailable {
                                    method: FieldName::new(name.to_cheap_string())
                                        .expect("a method name is a field name"),
                                    typ: receiver.typ(),
                                },
                                None => TypeErrorKind::UndefinedAssociatedFunction {
                                    owner: owner.clone(),
                                    name: FunctionName::clone(name),
                                },
                            },
                            DocumentRange::clone(name_range),
                        ));
                        return None;
                    };
                    if associated.is_method != method_call {
                        cx.errors.push(TypeError::new(
                            match method_call {
                                true => TypeErrorKind::NotAMethod {
                                    owner: owner.clone(),
                                    name: FunctionName::clone(name),
                                },
                                false => TypeErrorKind::MethodCalledAsAssociatedFunction {
                                    owner: owner.clone(),
                                    name: FunctionName::clone(name),
                                },
                            },
                            DocumentRange::clone(name_range),
                        ));
                        return None;
                    }
                    if !associated.is_pub
                        && associated.definition_range.document_id() != name_range.document_id()
                    {
                        cx.errors.push(TypeError::new(
                            TypeErrorKind::AssociatedFunctionNotPublic {
                                owner: owner.clone(),
                                name: FunctionName::clone(name),
                            },
                            DocumentRange::clone(name_range),
                        ));
                        return None;
                    }
                    primitive = associated.primitive;
                    let signature = associated.signature.clone()?;
                    if let Some(receiver) = &self_argument
                        && !signature.row.fields[0]
                            .typ
                            .bind(&receiver.typ(), &mut bindings)
                    {
                        cx.errors.push(TypeError::new(
                            TypeErrorKind::MethodNotAvailable {
                                method: FieldName::new(name.to_cheap_string())
                                    .expect("a method name is a field name"),
                                typ: receiver.typ(),
                            },
                            DocumentRange::clone(name_range),
                        ));
                        return None;
                    }
                    Some((signature, associated.definition_range.clone()))
                }
                None => match cx.scope.lookup(name.as_str()) {
                    Some(ScopeEntry::Function(FunctionScopeEntry {
                        signature: Some(signature),
                        range,
                    })) => {
                        if *range.document_id() == DocumentId::Prelude {
                            primitive = Primitive::of_function(name.as_str());
                        }
                        Some((signature.clone(), range.clone()))
                    }
                    Some(ScopeEntry::Variable(variable)) => {
                        let typ = variable.typ.clone();
                        let var_name = VarName::new(name.to_cheap_string())
                            .expect("a variable has a variable name");
                        cx.definition_links.push(DefinitionLink {
                            use_range: DocumentRange::clone(name_range),
                            definition_range: variable.range.clone(),
                        });
                        cx.annotations.push(HoverAnnotation::VarName {
                            range: DocumentRange::clone(name_range),
                            typ: typ.clone(),
                            var_name: var_name.clone(),
                        });
                        let Type::Data(DataType::Function(function)) = typ else {
                            cx.errors.push(TypeError::new(
                                TypeErrorKind::NotAFunction {
                                    name: FunctionName::clone(name),
                                },
                                DocumentRange::clone(name_range),
                            ));
                            return None;
                        };
                        let Callee::Function { report_range, .. } = callee else {
                            unreachable!("the callee is a function");
                        };
                        return typecheck_apply(var_name, function, arguments, report_range, cx);
                    }
                    Some(ScopeEntry::Function(FunctionScopeEntry {
                        signature: None, ..
                    }))
                    | None => {
                        cx.errors.push(TypeError::new(
                            TypeErrorKind::UndefinedFunction {
                                name: FunctionName::clone(name),
                            },
                            DocumentRange::clone(name_range),
                        ));
                        return None;
                    }
                },
            };
            let (signature, definition_range) = function.as_ref().expect("the function was found");
            cx.definition_links.push(DefinitionLink {
                use_range: DocumentRange::clone(name_range),
                definition_range: definition_range.clone(),
            });
            if signature.modifier == Modifier::Mut && !cx.surroundings.mutates() {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::MutCallOutsideMut,
                    DocumentRange::clone(report_range),
                ));
                return None;
            }
            if signature.modifier == Modifier::Test && !cx.surroundings.tests() {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::TestCallOutsideTest,
                    DocumentRange::clone(report_range),
                ));
                return None;
            }
            if signature.modifier == Modifier::State && signature.return_type != Type::HTML {
                cx.surroundings.require_state(
                    |position| TypeErrorKind::StateCallNotAllowed { position },
                    report_range,
                    cx.errors,
                );
            }
            (
                &signature.row,
                signature.declared,
                Target::Function(FunctionName::clone(name)),
            )
        }
        Callee::Element { element, .. } => {
            function = None;
            element_row = Row::of_element(element);
            (
                &element_row,
                0,
                Target::Element(HtmlElementKind::clone(element)),
            )
        }
    };

    let is_island_boundary = function.as_ref().is_some_and(|(signature, _)| {
        signature.modifier == Modifier::State && signature.return_type == Type::HTML
    }) && !cx.surroundings.inside_state_fn();
    if is_island_boundary
        && let (Some(receiver), Callee::Function { report_range, .. }) = (&self_argument, &callee)
        && !matches!(receiver.typ(), Type::Data(data) if cx.registry.is_storable(&data))
    {
        cx.errors.push(TypeError::new(
            TypeErrorKind::StateFnArgumentOutsideStateFn {
                name: VarName::self_value().as_str().to_string(),
                typ: receiver.typ(),
            },
            DocumentRange::clone(report_range),
        ));
    }

    let mut failed = false;
    let (supplied, rest_spread) = match arguments {
        CallArguments::Positional(values) => {
            // A position reaches only the declared parameters, while a name
            // reaches every field, including those the rest adds.
            let declared = &row.fields[usize::from(self_argument.is_some())..declared];
            let required = declared
                .iter()
                .rposition(|param| param.fallback.is_none())
                .map_or(0, |index| index + 1);
            // Too few arguments leave out parameters, which is reported below
            // as for a call by name, so `F()` fails like `<F/>`.
            if values.len() > declared.len() {
                let Callee::Function {
                    name, report_range, ..
                } = &callee
                else {
                    unreachable!("an element takes its attributes by name");
                };
                cx.errors.push(TypeError::new(
                    TypeErrorKind::FunctionArgumentCountMismatch {
                        name: FunctionName::clone(name),
                        expected: if required == declared.len() {
                            required.to_string()
                        } else {
                            format!("{required} to {}", declared.len())
                        },
                        found: values.len(),
                    },
                    DocumentRange::clone(report_range),
                ));
                return None;
            }
            (
                declared
                    .iter()
                    .zip(values)
                    .map(|(param, value)| (Receiver::Parameter(param), Argument::Expression(value)))
                    .collect(),
                None,
            )
        }
        CallArguments::Named {
            arguments: named,
            spread,
        } => {
            let mut supplied: Vec<(Receiver<'_>, Argument<'_>)> = Vec::with_capacity(named.len());
            let mut written: Vec<AttributeName> = Vec::with_capacity(named.len());
            for NamedArgument {
                name,
                range,
                argument,
            } in named
            {
                // A name is written once, whether it names a parameter or an
                // attribute for the rest.
                if written.contains(&name) {
                    cx.errors.push(TypeError::new(
                        TypeErrorKind::DuplicateName {
                            target: target.clone(),
                            name,
                        },
                        range,
                    ));
                    failed = true;
                    continue;
                }
                written.push(name.clone());
                // Names are compared ignoring case, here as for duplicates
                // and attributes, so `Title` passes the parameter `title`.
                let param = row
                    .fields
                    .iter()
                    .find(|param| param.name.as_str().eq_ignore_ascii_case(name.as_str()));
                let receiver = match (param, &row.tail) {
                    (Some(param), _) => Receiver::Parameter(param),
                    // An argument that names no field goes to the tail when
                    // the element accepts it, unless the row lacks it because
                    // the site of a spread already writes it.
                    (None, Tail::Element { element, lacks })
                        if element.accepts_attribute(name.as_str()) && !lacks.contains(&name) =>
                    {
                        Receiver::Attribute { name, element }
                    }
                    (None, _) => {
                        cx.errors.push(TypeError::new(
                            TypeErrorKind::DoesNotAccept {
                                target: target.clone(),
                                name,
                            },
                            range,
                        ));
                        failed = true;
                        continue;
                    }
                };
                supplied.push((receiver, argument));
            }
            if let (Some((spread_name, spread_range)), Some(enclosing_rest)) =
                (&spread, cx.enclosing_rest)
                && spread_name == enclosing_rest.name
            {
                check_spread(
                    enclosing_rest,
                    &target,
                    row,
                    &written,
                    spread_range,
                    cx.errors,
                );
            }
            (supplied, spread.map(|(name, _)| name))
        }
    };

    // A parameter that is not supplied is read from the enclosing function
    // when the caller's rest adds it, since the rest adds it to the enclosing
    // function for exactly this purpose. Otherwise it takes its fallback
    // value, and without one it is missing.
    let mut typed: Vec<(VarName, CallArg)> = Vec::with_capacity(row.fields.len());
    if let Some(self_argument) = self_argument {
        typed.push((VarName::self_value(), CallArg::Written(*self_argument)));
    }
    let mut missing: Vec<&str> = Vec::new();
    for param in &row.fields {
        if typed.iter().any(|(name, _)| *name == param.name)
            || supplied.iter().any(
                |(receiver, _)| matches!(receiver, Receiver::Parameter(p) if p.name == param.name),
            )
        {
            continue;
        }
        if rest_spread.is_some()
            && cx
                .enclosing_rest
                .is_some_and(|rest| rest.row.fields.iter().any(|field| field.name == param.name))
        {
            // The rest adds the parameter to the enclosing function, outside
            // every loop and lambda of its body.
            if param.typ == Type::HTML
                && let Some(body) = cx.surroundings.outermost_body()
            {
                let report_range = match &callee {
                    Callee::Function { report_range, .. } => report_range,
                    Callee::Element { tag_range, .. } => tag_range,
                };
                cx.errors.push(TypeError::new(
                    TypeErrorKind::HtmlUsedOutside {
                        name: param.name.clone(),
                        body,
                    },
                    DocumentRange::clone(report_range),
                ));
                failed = true;
            }
            if is_island_boundary
                && !matches!(&param.typ, Type::Data(data) if cx.registry.is_storable(data))
                && let Callee::Function { report_range, .. } = &callee
            {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::StateFnArgumentOutsideStateFn {
                        name: param.name.as_str().to_string(),
                        typ: param.typ.clone(),
                    },
                    DocumentRange::clone(report_range),
                ));
            }
            typed.push((param.name.clone(), CallArg::Forwarded(param.name.clone())));
        } else if param.fallback.is_none() {
            missing.push(param.name.as_str());
        }
    }
    if !missing.is_empty() {
        let Callee::Function {
            name, report_range, ..
        } = &callee
        else {
            unreachable!("an element has no parameters to leave out");
        };
        cx.errors.push(TypeError::new(
            TypeErrorKind::MissingArguments {
                name: FunctionName::clone(name),
                args: missing.join(", "),
            },
            DocumentRange::clone(report_range),
        ));
        failed = true;
    }

    let mut attributes: Vec<(AttributeName, TypedAttribute)> = Vec::new();
    let mut supplied = supplied;
    while !supplied.is_empty() {
        let ready = supplied
            .iter()
            .position(|(receiver, argument)| match (receiver, argument) {
                (Receiver::Parameter(param), Argument::Expression(expr))
                    if needs_expected_type(expr) =>
                {
                    match (expr, &param.typ) {
                        (ParsedExpr::Lambda { .. }, Type::Data(DataType::Function(function))) => {
                            function
                                .parameters
                                .iter()
                                .all(|parameter| parameter.substitute(&bindings).is_some())
                        }
                        _ => param.typ.substitute(&bindings).is_some(),
                    }
                }
                _ => true,
            });
        let (receiver, argument) = supplied.remove(ready.unwrap_or(0));
        let declared = match &receiver {
            Receiver::Parameter(param) => param.typ.clone(),
            Receiver::Attribute { name, element } => {
                let event = match name.as_str().to_ascii_lowercase().as_str() {
                    "on:click" => Some("PointerEvent"),
                    "on:input" => Some("InputEvent"),
                    "on:keydown" => Some("KeyboardEvent"),
                    "on:focusin" | "on:focusout" => Some("FocusEvent"),
                    _ => None,
                };
                match event {
                    Some(event) => Type::Data(DataType::Function(FunctionType {
                        modifier: Modifier::Mut,
                        parameters: vec![Type::Data(DataType::Named {
                            module: DocumentId::Prelude,
                            name: TypeName::new(CheapString::new(event.to_string()))
                                .expect("an event is a type name"),
                        })],
                        result: Box::new(Type::UNIT),
                    })),
                    None if element.is_boolean_attribute(name.as_str()) => Type::BOOL,
                    None => Type::STRING,
                }
            }
        };
        let (value, range) = match argument {
            Argument::Text(text, range) => (
                TypedExpr::StringLiteral {
                    value: text
                        .cook(&mut |ch, range| {
                            cx.errors.push(TypeError::new(
                                TypeErrorKind::InvalidEscapeSequence { ch },
                                range,
                            ));
                        })
                        .unwrap_or_else(|| CheapString::new(String::new())),
                },
                range,
            ),
            // A name alone was supplied, so a parameter is not reported as
            // missing, but it has no value.
            Argument::Bare(range) => {
                cx.errors.push(TypeError::new(
                    TypeErrorKind::AttributeWithoutValue {
                        attr: range.as_str().to_string(),
                        expected: declared,
                    },
                    range,
                ));
                failed = true;
                continue;
            }
            Argument::Expression(expr) => {
                let value = match (expr, &declared) {
                    (
                        ParsedExpr::Lambda {
                            modifier,
                            params,
                            return_type,
                            body,
                            range,
                        },
                        Type::Data(DataType::Function(function)),
                    ) => typecheck_lambda(
                        modifier.as_ref(),
                        params,
                        return_type.as_deref(),
                        body,
                        range,
                        function
                            .parameters
                            .iter()
                            .map(|parameter| parameter.substitute(&bindings))
                            .collect::<Option<Vec<_>>>()
                            .as_deref(),
                        function.result.substitute(&bindings).as_ref(),
                        cx,
                    ),
                    _ => typecheck_expr(expr, declared.substitute(&bindings).as_ref(), cx),
                };
                let Some(value) = value else {
                    failed = true;
                    continue;
                };
                (value, expr.range().clone())
            }
        };
        let found = value.typ();
        if !declared.bind(&found, &mut bindings) {
            cx.errors.push(TypeError::new(
                TypeErrorKind::TypeMismatch {
                    context: match receiver {
                        Receiver::Parameter(_) => TypeMismatchContext::FunctionArgument,
                        Receiver::Attribute { .. } => TypeMismatchContext::Attribute,
                    },
                    expected: declared.substitute(&bindings).unwrap_or(declared),
                    found,
                },
                range,
            ));
            failed = true;
            continue;
        }
        if is_island_boundary
            && !matches!(&found, Type::Data(data) if cx.registry.is_storable(data))
        {
            let name = match &receiver {
                Receiver::Parameter(param) => param.name.as_str().to_string(),
                Receiver::Attribute { name, .. } => name.as_str().to_string(),
            };
            cx.errors.push(TypeError::new(
                TypeErrorKind::StateFnArgumentOutsideStateFn { name, typ: found },
                range,
            ));
        }
        match receiver {
            Receiver::Parameter(param) => {
                typed.push((param.name.clone(), CallArg::Written(value)));
            }
            // The expected type was chosen from what the attribute is, and
            // the value has that type. A name written twice was reported
            // above, so every name is new.
            Receiver::Attribute { name, .. } => {
                let attribute = match declared {
                    Type::BOOL => TypedAttribute::Presence(value),
                    Type::Data(DataType::Function(_)) => TypedAttribute::Handler(value),
                    _ => TypedAttribute::Value(value),
                };
                assert!(
                    !attributes.iter().any(|(written, _)| *written == name),
                    "an attribute is written twice"
                );
                attributes.push((name, attribute));
            }
        }
    }
    if failed {
        return None;
    }

    let attrs = TypedAttrs {
        attributes,
        spread: rest_spread,
    };
    match callee {
        Callee::Function {
            owner,
            name,
            report_range,
            ..
        } => {
            let (signature, definition_range) = function
                .as_ref()
                .expect("a function callee has its signature");
            let mut bounds_hold = true;
            for (param, bound) in &signature.type_params {
                let argument = bindings
                    .get(param)
                    .expect("the receiver and the arguments bind every type parameter");
                let holds = match bound {
                    Some(Bound::Storable) => cx.registry.is_storable(argument),
                    None => true,
                };
                if !holds {
                    cx.errors.push(TypeError::new(
                        TypeErrorKind::TypeArgumentNotStorable {
                            function: FunctionName::clone(name),
                            param: param.clone(),
                            typ: argument.clone(),
                        },
                        DocumentRange::clone(report_range),
                    ));
                    bounds_hold = false;
                }
            }
            if !bounds_hold {
                return None;
            }
            let args: Vec<(VarName, CallArg)> = row
                .fields
                .iter()
                .filter_map(|param| {
                    let value = match typed.iter().position(|(name, _)| *name == param.name) {
                        Some(index) => typed.swap_remove(index).1,
                        None => {
                            let fallback = param.fallback.clone()?;
                            if is_island_boundary
                                && !matches!(&param.typ, Type::Data(data) if cx.registry.is_storable(data))
                            {
                                cx.errors.push(TypeError::new(
                                    TypeErrorKind::StateFnFallbackOutsideStateFn {
                                        name: param.name.clone(),
                                        typ: param.typ.clone(),
                                    },
                                    DocumentRange::clone(report_range),
                                ));
                            }
                            CallArg::Written(fallback)
                        }
                    };
                    Some((param.name.clone(), value))
                })
                .collect();

            let rest = match signature.rest_param.clone() {
                Some(rest_param) => Some((rest_param, Box::new(attrs))),
                None => {
                    // A spread into a callee that declares no rest is not a
                    // mistake: the spread passes on the arguments of the
                    // parameters the rest adds, and those are passed
                    // explicitly above, so nothing is left for it to forward.
                    assert!(
                        attrs.attributes.is_empty(),
                        "{} declares no rest, but the call site supplies attributes for one",
                        name.as_str()
                    );
                    None
                }
            };

            let typ = signature
                .return_type
                .substitute(&bindings)
                .expect("the receiver and the arguments bind every type parameter");
            if let Some(primitive) = primitive {
                let args = args
                    .into_iter()
                    .map(|(_, arg)| match arg {
                        CallArg::Written(expr) => expr,
                        CallArg::Forwarded(_) => {
                            unreachable!("a primitive takes no forwarded arguments")
                        }
                    })
                    .collect::<Vec<TypedExpr>>();
                return Some(primitive.call(&args, typ));
            }
            let type_args: Vec<(TypeName, DataType)> = signature
                .type_params
                .iter()
                .map(|(name, _)| Some((name.clone(), bindings.get(name)?.clone())))
                .collect::<Option<_>>()
                .expect("the receiver and the arguments bind every type parameter");
            if !type_args.is_empty() {
                cx.generic_calls.push(GenericCall {
                    module: definition_range.document_id().clone(),
                    owner: owner.clone(),
                    name: name.clone(),
                    type_args: type_args.clone(),
                    range: report_range.clone(),
                });
            }
            Some(TypedExpr::Call {
                owner,
                function_name: name.clone(),
                module: definition_range.document_id().clone(),
                type_args,
                args,
                rest,
                is_island_boundary,
                typ,
            })
        }
        Callee::Element { element, .. } => Some(TypedExpr::Element {
            element: element.clone(),
            attrs,
            children: Box::new(
                match typed
                    .into_iter()
                    .find(|(name, _)| name.as_str() == "children")
                {
                    Some((_, children)) => children,
                    None => CallArg::Written(TypedExpr::HtmlConcat { parts: Vec::new() }),
                },
            ),
        }),
    }
}

fn needs_expected_type(expr: &ParsedExpr) -> bool {
    match expr {
        ParsedExpr::Lambda { params, .. } => params.iter().any(|param| param.var_type.is_none()),
        ParsedExpr::Option { value: None, .. } => true,
        ParsedExpr::Option {
            value: Some(value), ..
        } => needs_expected_type(value),
        ParsedExpr::Array { elements, .. } => {
            elements.is_empty() || elements.iter().any(needs_expected_type)
        }
        ParsedExpr::Tuple { elements, .. } => elements.iter().any(needs_expected_type),
        _ => false,
    }
}
