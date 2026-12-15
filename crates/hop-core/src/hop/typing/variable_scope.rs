use super::surroundings::{RepeatedBody, Surroundings};
use super::r#type::Type;
use super::type_env::FunctionSignature;
use super::type_error::{TypeError, TypeErrorKind};
use crate::document::{CheapString, DocumentRange};
use crate::symbols::var_name::VarName;
use std::collections::HashMap;

/// The VariableScope tracks the names in scope.
#[derive(Debug, Clone)]
pub struct VariableScope {
    functions: HashMap<CheapString, FunctionScopeEntry>,
    variables: HashMap<CheapString, VariableScopeEntry>,
    operations: Vec<VarName>,
}

/// What a name in scope refers to.
#[derive(Debug, Clone, Copy)]
pub enum ScopeEntry<'a> {
    Variable(&'a VariableScopeEntry),
    Function(&'a FunctionScopeEntry),
}

/// A variable in scope: its type, the range where it was bound, and
/// whether it has been accessed.
#[derive(Debug, Clone)]
pub struct VariableScopeEntry {
    pub typ: Type,
    pub range: DocumentRange,
    accessed: bool,
    variables_before: usize,
    /// Whether the code checked so far uses the Html value on the path
    /// being checked.
    used: bool,
}

/// A function the module declares or imports, and the range of its
/// declaration.
#[derive(Debug, Clone)]
pub struct FunctionScopeEntry {
    /// None when the signature did not resolve, which was reported at the
    /// declaration.
    pub signature: Option<FunctionSignature>,
    pub range: DocumentRange,
}

/// How a use of an Html value breaks the rule that it is used at most once
/// on every path, and never in a loop or lambda body it is bound outside of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HtmlMisuse {
    /// The path already uses the value.
    Again,
    /// The use is in a body the value is bound outside of, so it would be
    /// used in every run of the body.
    Outside(RepeatedBody),
}

impl VariableScope {
    pub fn new(functions: HashMap<CheapString, FunctionScopeEntry>) -> Self {
        VariableScope {
            functions,
            variables: HashMap::new(),
            operations: Vec::new(),
        }
    }

    pub fn variables_bound(&self) -> usize {
        self.operations.len()
    }

    /// Bind the name to the given type in the environment, or report that
    /// it is already defined, as a variable or as a function. Returns
    /// whether the name was bound.
    pub fn push(
        &mut self,
        name: VarName,
        typ: Type,
        range: DocumentRange,
        errors: &mut Vec<TypeError>,
    ) -> bool {
        if self.variables.contains_key(name.as_str()) || self.functions.contains_key(name.as_str())
        {
            errors.push(TypeError::new(
                TypeErrorKind::VariableAlreadyDefined { name },
                range,
            ));
            return false;
        }
        self.variables.insert(
            name.to_cheap_string(),
            VariableScopeEntry {
                typ,
                range,
                accessed: false,
                variables_before: self.operations.len(),
                used: false,
            },
        );
        self.operations.push(name);
        true
    }

    /// Undo the latest push operation, and report the variable if it was
    /// never accessed.
    pub fn pop(&mut self, errors: &mut Vec<TypeError>) {
        let name = self
            .operations
            .pop()
            .expect("Tried to pop from empty variable scope");
        let Some(entry) = self.variables.remove(name.as_str()) else {
            unreachable!("{name} was pushed");
        };
        if entry.accessed {
            return;
        }
        let kind = match entry.typ {
            Type::Html(_) => TypeErrorKind::HtmlUnused { name },
            Type::Data(_) => TypeErrorKind::UnusedVariable { var_name: name },
        };
        errors.push(TypeError::new(kind, entry.range));
    }

    /// Record a use of the Html value bound to `name` on the path being
    /// checked, or say how the use breaks the rule.
    pub fn use_html(
        &mut self,
        name: &VarName,
        surroundings: &Surroundings,
    ) -> Result<(), HtmlMisuse> {
        let Some(entry) = self.variables.get_mut(name.as_str()) else {
            unreachable!("{name} is not a variable");
        };
        if let Some(body) = surroundings.outermost_body_entered_after(entry.variables_before) {
            return Err(HtmlMisuse::Outside(body));
        }
        if entry.used {
            return Err(HtmlMisuse::Again);
        }
        entry.used = true;
        Ok(())
    }

    /// The names whose Html values the path being checked uses.
    pub fn html_uses(&self) -> Vec<VarName> {
        self.operations
            .iter()
            .filter(|name| self.variables[name.as_str()].used)
            .cloned()
            .collect()
    }

    /// Make `uses` the names whose Html values the path being checked uses,
    /// as when checking an arm of a match from the uses before it.
    pub fn set_html_uses(&mut self, uses: &[VarName]) {
        for name in &self.operations {
            if let Some(entry) = self.variables.get_mut(name.as_str()) {
                entry.used = uses.contains(name);
            }
        }
    }

    /// Access the entry behind a name in the environment.
    pub fn lookup(&mut self, name: &str) -> Option<ScopeEntry<'_>> {
        if let Some(variable) = self.variables.get_mut(name) {
            variable.accessed = true;
            return Some(ScopeEntry::Variable(variable));
        }
        self.functions.get(name).map(ScopeEntry::Function)
    }
}
