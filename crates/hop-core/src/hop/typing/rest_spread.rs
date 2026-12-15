//! The rows of rest parameters and the spreads that forward them.
//!
//! A function may declare a rest parameter and must forward it with exactly
//! one `...name` spread. The row the rest is annotated with decides the
//! parameters the rest adds to the function. This runs before any body is
//! checked, because a call site needs the parameters its callee ends up with.

use std::collections::{BTreeSet, HashMap};

use super::r#type::Type;
use super::type_env::{FunctionSignature, Name, NameKind, Row, Tail};
use crate::definition_link::DefinitionLink;
use crate::dependency_graph::DependencyGraph;
use crate::document::{CheapString, DocumentRange};
use crate::hop::parsing::{
    ParsedArguments, ParsedAttribute, ParsedExpr, ParsedFunctionDeclaration, ParsedMarkup,
    ParsedNamedArgument, ParsedParameter, ParsedRow,
};
use crate::hop::typing::type_error::{Target, TypeError, TypeErrorKind};
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::var_name::VarName;

pub struct EnclosingRest<'a> {
    pub name: &'a VarName,
    pub annotation: &'a ParsedRow,
    pub params: &'a [ParsedParameter],
    pub base: Target,
    pub row: Row,
}

pub fn collect_spreads(expr: &ParsedExpr, out: &mut Vec<(VarName, DocumentRange)>) {
    match expr {
        ParsedExpr::Markup { markup } => collect_spreads_in_markup(markup, out),
        ParsedExpr::Call {
            args: ParsedArguments::Named(arguments),
            ..
        } => {
            for argument in arguments {
                if let ParsedNamedArgument::Spread { name, range } = argument {
                    out.push((name.clone(), range.clone()));
                }
            }
        }
        _ => {}
    }
    expr.for_each_child(&mut |child| collect_spreads(child, out));
}

fn collect_spreads_in_markup(markup: &ParsedMarkup, out: &mut Vec<(VarName, DocumentRange)>) {
    if let ParsedMarkup::Element { attributes, .. } | ParsedMarkup::Call { attributes, .. } = markup
    {
        for attr in attributes {
            if let ParsedAttribute::Spread { name, range } = attr {
                out.push((name.clone(), range.clone()));
            }
        }
    }

    for expr in markup.expressions() {
        collect_spreads(expr, out);
    }

    for child in markup.children() {
        collect_spreads_in_markup(child, out);
    }
}

pub fn pair_rest_spread(
    rest_param: Option<(&FunctionName, (&VarName, &DocumentRange))>,
    spreads: Vec<(VarName, DocumentRange)>,
    errors: &mut Vec<TypeError>,
) {
    let rest_name = rest_param.map(|(_, (name, _))| name);
    let mut valid: Vec<(VarName, DocumentRange)> = Vec::new();
    for (spread_name, spread_range) in spreads {
        match rest_name {
            Some(rn) if spread_name == *rn => valid.push((spread_name, spread_range)),
            _ => errors.push(TypeError::new(
                TypeErrorKind::SpreadNotDeclaredRest { name: spread_name },
                spread_range,
            )),
        }
    }
    for (spread_name, spread_range) in valid.iter().skip(1) {
        errors.push(TypeError::new(
            TypeErrorKind::RestSpreadMoreThanOnce {
                name: spread_name.clone(),
            },
            spread_range.clone(),
        ));
    }
    if let Some((owner, (name, range))) = rest_param {
        if valid.is_empty() {
            errors.push(TypeError::new(
                TypeErrorKind::RestNeverSpread {
                    function: owner.clone(),
                    name: name.clone(),
                },
                range.clone(),
            ));
        }
    }
}

fn row_accepts(row: &Row, name: &AttributeName) -> bool {
    row.fields
        .iter()
        .any(|field| field.name.as_str().eq_ignore_ascii_case(name.as_str()))
        || matches!(&row.tail, Tail::Element { element, lacks }
            if element.accepts_attribute(name.as_str()) && !lacks.contains(name))
}

fn omit_suggestion(row: &ParsedRow, extra: &[AttributeName]) -> String {
    let (base, names): (String, Vec<&str>) = match row {
        ParsedRow::Omit { row, names, .. } => (
            row.to_string(),
            names.iter().map(|(name, _)| name.as_str()).collect(),
        ),
        _ => (row.to_string(), Vec::new()),
    };
    let names = names
        .into_iter()
        .chain(extra.iter().map(|name| name.as_str()))
        .map(|name| format!(", \"{name}\""))
        .collect::<String>();
    match names.is_empty() {
        true => base,
        false => format!("Omit[{base}{names}]"),
    }
}

fn resolve_row(
    row: &ParsedRow,
    names: &HashMap<CheapString, Name>,
    settled: &HashMap<CheapString, FunctionSignature>,
    errors: &mut Vec<TypeError>,
    definition_links: &mut Vec<DefinitionLink>,
) -> Option<(Target, Row)> {
    match row {
        ParsedRow::Params {
            function,
            function_range,
            ..
        } => match names.get(function.as_str()) {
            Some(Name {
                kind: NameKind::Function,
                definition_range,
                ..
            }) => {
                definition_links.push(DefinitionLink {
                    use_range: function_range.clone(),
                    definition_range: definition_range.clone(),
                });
                let signature = settled.get(function.as_str())?;
                if !signature.type_params.is_empty() {
                    errors.push(TypeError::new(
                        TypeErrorKind::ParamsOfGenericFunction {
                            name: function.clone(),
                        },
                        function_range.clone(),
                    ));
                    return None;
                }
                Some((Target::Function(function.clone()), signature.row.clone()))
            }
            Some(_) => {
                errors.push(TypeError::new(
                    TypeErrorKind::ParamsOfNonFunction {
                        name: function.clone(),
                    },
                    function_range.clone(),
                ));
                None
            }
            None => {
                errors.push(TypeError::new(
                    TypeErrorKind::UndefinedFunction {
                        name: function.clone(),
                    },
                    function_range.clone(),
                ));
                None
            }
        },
        ParsedRow::Element { element, .. } => {
            Some((Target::Element(element.clone()), Row::of_element(element)))
        }
        ParsedRow::Omit {
            row: inner,
            names: omitted,
            ..
        } => {
            let (base, mut resolved_row) =
                resolve_row(inner, names, settled, errors, definition_links)?;
            for (name, range) in omitted {
                if let Some(index) = resolved_row
                    .fields
                    .iter()
                    .position(|field| field.name.as_str().eq_ignore_ascii_case(name.as_str()))
                {
                    resolved_row.fields.remove(index);
                } else if let Tail::Element { element, lacks } = &mut resolved_row.tail
                    && element.accepts_attribute(name.as_str())
                    && !lacks.contains(name)
                {
                    lacks.push(name.clone());
                } else {
                    errors.push(TypeError::new(
                        TypeErrorKind::OmitNameNotInRow {
                            name: name.clone(),
                            row: inner.to_string(),
                        },
                        range.clone(),
                    ));
                }
            }
            Some((base, resolved_row))
        }
    }
}

pub fn resolve_rest_rows(
    functions: &[&ParsedFunctionDeclaration],
    declared: &HashMap<CheapString, FunctionSignature>,
    names: &HashMap<CheapString, Name>,
    errors: &mut Vec<TypeError>,
    definition_links: &mut Vec<DefinitionLink>,
) -> (
    HashMap<CheapString, FunctionSignature>,
    HashMap<CheapString, Target>,
) {
    let mut row_graph: DependencyGraph<CheapString> = DependencyGraph::new();
    for function in functions {
        let mut references = BTreeSet::new();
        if let Some(rest) = &function.rest_param
            && let ParsedRow::Params { function: base, .. } = rest.row.base()
            && functions
                .iter()
                .any(|other| other.name.as_str() == base.as_str() && other.rest_param.is_some())
        {
            references.insert(base.to_cheap_string());
        }
        row_graph.set_dependencies(function.name.to_cheap_string(), references);
    }

    let mut settled = declared.clone();
    let mut rest_bases = HashMap::new();
    for scc in row_graph.sorted_sccs() {
        let is_cycle = scc.len() > 1 || scc.iter().any(|name| row_graph.depends_on(name, name));
        for name in &scc {
            let Some(function) = functions
                .iter()
                .find(|function| function.name.as_str() == name.as_str())
            else {
                continue;
            };
            let (Some(rest), Some(signature)) = (&function.rest_param, declared.get(name)) else {
                continue;
            };
            if is_cycle {
                errors.push(TypeError::new(
                    TypeErrorKind::RestRowCycle {
                        name: function.name.clone(),
                    },
                    rest.row.range().clone(),
                ));
                continue;
            }
            let Some((base, rest_row)) =
                resolve_row(&rest.row, names, &settled, errors, definition_links)
            else {
                continue;
            };
            if signature.return_type != Type::HTML
                && rest_row.fields.iter().any(|field| field.typ == Type::HTML)
            {
                errors.push(TypeError::new(
                    TypeErrorKind::HtmlParameterWithoutHtmlResult,
                    rest.range.clone(),
                ));
            }
            let mut fields = signature.row.fields[..signature.declared].to_vec();
            let colliding: Vec<_> = function
                .params
                .iter()
                .filter(|param| {
                    row_accepts(&rest_row, &AttributeName::from(param.var_name.clone()))
                })
                .collect();
            let names: Vec<AttributeName> = colliding
                .iter()
                .map(|param| AttributeName::from(param.var_name.clone()))
                .collect();
            for param in colliding {
                errors.push(TypeError::new(
                    TypeErrorKind::DeclaredParamInRest {
                        name: param.var_name.clone(),
                        suggestion: omit_suggestion(&rest.row, &names),
                    },
                    param.var_name_range.clone(),
                ));
            }
            fields.extend(rest_row.fields);
            settled.insert(
                name.clone(),
                FunctionSignature {
                    row: Row {
                        fields,
                        tail: rest_row.tail,
                    },
                    ..signature.clone()
                },
            );
            rest_bases.insert(name.clone(), base);
        }
    }
    (settled, rest_bases)
}

pub fn check_spread(
    rest: &EnclosingRest<'_>,
    target: &Target,
    target_row: &Row,
    written: &[AttributeName],
    spread_range: &DocumentRange,
    errors: &mut Vec<TypeError>,
) {
    if *target != rest.base {
        let omitted: Vec<AttributeName> = written
            .iter()
            .cloned()
            .chain(
                rest.params
                    .iter()
                    .map(|param| AttributeName::from(param.var_name.clone())),
            )
            .filter(|name| row_accepts(target_row, name))
            .collect();
        let target_base = match target {
            Target::Element(element) => element.params_name(),
            Target::Function(callee) => format!("Params[{}]", callee.as_str()),
        };
        let names = omitted
            .iter()
            .map(|name| format!(", \"{}\"", name.as_str()))
            .collect::<String>();
        errors.push(TypeError::new(
            TypeErrorKind::RestSpreadIntoOtherBase {
                rest: rest.base.clone(),
                target: target.clone(),
                suggestion: match names.is_empty() {
                    true => format!("...{}: {target_base}", rest.name.as_str()),
                    false => format!("...{}: Omit[{target_base}{names}]", rest.name.as_str()),
                },
            },
            spread_range.clone(),
        ));
        return;
    }

    let twice: Vec<AttributeName> = written
        .iter()
        .filter(|name| row_accepts(&rest.row, name))
        .cloned()
        .collect();
    for name in &twice {
        errors.push(TypeError::new(
            TypeErrorKind::WrittenAndInRest {
                name: name.clone(),
                suggestion: omit_suggestion(rest.annotation, &twice),
            },
            spread_range.clone(),
        ));
    }
}
