use std::collections::HashMap;
use std::fmt;

use super::r#type::{DataType, Type, TypeHead};
use super::type_env::FunctionSignature;
use super::type_error::{TypeError, TypeErrorKind};
use crate::document::{CheapString, DocumentRange};
use crate::document_id::DocumentId;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;

/// The VariableScope tracks the names in scope.
#[derive(Debug, Clone)]
pub struct VariableScope {
    entries: HashMap<CheapString, ScopeEntry>,
    operations: Vec<VarName>,
    /// The loop and lambda bodies around the code being checked, outermost
    /// first.
    bodies: Vec<Body>,
    context: Context,
    pub generic_calls: Vec<GenericCall>,
}

#[derive(Debug, Clone)]
pub struct GenericCall {
    pub module: DocumentId,
    pub owner: Option<TypeHead>,
    pub name: FunctionName,
    pub type_args: Vec<(TypeName, DataType)>,
    pub range: DocumentRange,
}

/// A loop or lambda body around the code being checked.
#[derive(Debug, Clone)]
enum Body {
    Loop,
    Lambda {
        needs_position: Option<Vec<TypeError>>,
    },
}

#[derive(Debug, Clone, Copy)]
pub enum Context {
    State,
    Placed,
    Outside(Position),
    Undecided,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Position {
    PureFn,
    MutFn,
    TestFn,
    InitialValue,
    Key,
}

/// A body that runs any number of times for each run of the code around
/// it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RepeatedBody {
    Loop,
    Lambda,
}

impl fmt::Display for RepeatedBody {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RepeatedBody::Loop => write!(f, "loop"),
            RepeatedBody::Lambda => write!(f, "lambda"),
        }
    }
}

/// What a name in scope refers to.
#[derive(Debug, Clone)]
pub enum ScopeEntry {
    Variable(VariableScopeEntry),
    Function(FunctionScopeEntry),
}

/// A variable in scope: its type, the range where it was bound, and
/// whether it has been accessed.
#[derive(Debug, Clone)]
pub struct VariableScopeEntry {
    pub typ: Type,
    pub range: DocumentRange,
    pub accessed: bool,
    /// The number of loop and lambda bodies around the binding.
    bodies: usize,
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
    pub fn new() -> Self {
        VariableScope {
            entries: HashMap::new(),
            operations: Vec::new(),
            bodies: Vec::new(),
            context: Context::Outside(Position::PureFn),
            generic_calls: Vec::new(),
        }
    }

    pub fn mutates(&self) -> bool {
        matches!(self.context, Context::Outside(Position::MutFn))
    }

    pub fn tests(&self) -> bool {
        matches!(self.context, Context::Outside(Position::TestFn))
    }

    pub fn holds_state(&self) -> bool {
        matches!(self.context, Context::State)
    }

    pub fn set_context(&mut self, context: Context) -> Context {
        std::mem::replace(&mut self.context, context)
    }

    pub fn enter_markup(&mut self) -> Context {
        match self.context {
            Context::State => Context::State,
            outer @ (Context::Placed | Context::Outside(_) | Context::Undecided) => {
                self.context = Context::Placed;
                outer
            }
        }
    }

    pub fn require_position(
        &mut self,
        error: impl FnOnce(Position) -> TypeErrorKind,
        range: &DocumentRange,
        errors: &mut Vec<TypeError>,
    ) {
        match self.context {
            Context::State | Context::Placed => {}
            Context::Outside(position) => {
                errors.push(TypeError::new(error(position), range.clone()));
            }
            Context::Undecided => {
                let Some(Body::Lambda {
                    needs_position: Some(needs_position),
                }) = self
                    .bodies
                    .iter_mut()
                    .rev()
                    .find(|body| matches!(body, Body::Lambda { .. }))
                else {
                    unreachable!("an undecided context is the body of an undecided lambda");
                };
                needs_position.push(TypeError::new(error(Position::PureFn), range.clone()));
            }
        }
    }

    pub fn require_state(
        &mut self,
        error: impl FnOnce(Position) -> TypeErrorKind,
        range: &DocumentRange,
        errors: &mut Vec<TypeError>,
    ) {
        match self.context {
            Context::State => {}
            Context::Placed | Context::Undecided => {
                errors.push(TypeError::new(error(Position::PureFn), range.clone()));
            }
            Context::Outside(position) => {
                errors.push(TypeError::new(error(position), range.clone()));
            }
        }
    }

    /// Bring a function into scope for every body of the module. Functions
    /// are declared before any variable is pushed, and never popped.
    ///
    /// Returns an error if the name is already defined.
    pub fn declare_function(
        &mut self,
        name: CheapString,
        signature: Option<FunctionSignature>,
        range: DocumentRange,
    ) -> Result<(), ()> {
        assert!(
            self.operations.is_empty(),
            "a function is declared beneath variables"
        );
        if self.entries.contains_key(&name) {
            return Err(());
        }
        self.entries.insert(
            name,
            ScopeEntry::Function(FunctionScopeEntry { signature, range }),
        );
        Ok(())
    }

    /// Bind the name to the given type in the environment.
    ///
    /// Returns an error if the name is already defined, as a variable or as
    /// a function.
    pub fn push(&mut self, name: VarName, typ: Type, range: DocumentRange) -> Result<(), ()> {
        if self.entries.contains_key(name.as_str()) {
            return Err(());
        }
        self.entries.insert(
            name.to_cheap_string(),
            ScopeEntry::Variable(VariableScopeEntry {
                typ,
                range,
                accessed: false,
                bodies: self.bodies.len(),
                used: false,
            }),
        );
        self.operations.push(name);
        Ok(())
    }

    /// Undo the latest push operation.
    pub fn pop(&mut self) -> (VarName, VariableScopeEntry) {
        let name = self
            .operations
            .pop()
            .expect("Tried to pop from empty variable scope");
        match self.entries.remove(name.as_str()) {
            Some(ScopeEntry::Variable(entry)) => (name, entry),
            Some(ScopeEntry::Function(_)) | None => unreachable!("{name} was pushed as a variable"),
        }
    }

    /// Check the code from here up to the matching `exit_loop` as a loop
    /// body, which runs any number of times.
    pub fn enter_loop(&mut self) {
        self.bodies.push(Body::Loop);
    }

    pub fn exit_loop(&mut self) {
        let Some(Body::Loop) = self.bodies.pop() else {
            panic!("exit_loop without a matching enter_loop");
        };
    }

    /// Check the code from here up to the matching `exit_lambda` as the body
    /// of a lambda, which runs any number of times, in `context`. Returns
    /// the context around the lambda.
    pub fn enter_lambda(&mut self, context: Context) -> Context {
        self.bodies.push(Body::Lambda {
            needs_position: matches!(context, Context::Undecided).then(Vec::new),
        });
        self.set_context(context)
    }

    /// Leave the body of a lambda, back to the context `outer` around it.
    pub fn exit_lambda(
        &mut self,
        outer: Context,
        is_html: Option<bool>,
        errors: &mut Vec<TypeError>,
    ) {
        self.context = outer;
        let Some(Body::Lambda { needs_position }) = self.bodies.pop() else {
            panic!("exit_lambda without a matching enter_lambda");
        };
        if let (Some(needs_position), Some(false)) = (needs_position, is_html) {
            errors.extend(needs_position);
        }
    }

    /// The outermost loop or lambda body around the code being checked, in
    /// which a rest spread would pass on the Html of the parameters it adds
    /// in every run.
    pub fn outermost_body(&self) -> Option<RepeatedBody> {
        self.bodies.first().map(|body| match body {
            Body::Loop => RepeatedBody::Loop,
            Body::Lambda { .. } => RepeatedBody::Lambda,
        })
    }

    /// Record a use of the Html value bound to `name` on the path being
    /// checked, or say how the use breaks the rule.
    pub fn use_html(&mut self, name: &VarName) -> Result<(), HtmlMisuse> {
        let Some(ScopeEntry::Variable(entry)) = self.entries.get_mut(name.as_str()) else {
            unreachable!("{name} is not a variable");
        };
        if let Some(body) = self.bodies.get(entry.bodies) {
            return Err(HtmlMisuse::Outside(match body {
                Body::Loop => RepeatedBody::Loop,
                Body::Lambda { .. } => RepeatedBody::Lambda,
            }));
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
            .filter(|name| {
                matches!(&self.entries[name.as_str()], ScopeEntry::Variable(entry) if entry.used)
            })
            .cloned()
            .collect()
    }

    /// Make `uses` the names whose Html values the path being checked uses,
    /// as when checking an arm of a match from the uses before it.
    pub fn set_html_uses(&mut self, uses: &[VarName]) {
        for name in &self.operations {
            if let Some(ScopeEntry::Variable(entry)) = self.entries.get_mut(name.as_str()) {
                entry.used = uses.contains(name);
            }
        }
    }

    /// Access the entry behind a name in the environment.
    pub fn lookup(&mut self, name: &str) -> Option<&ScopeEntry> {
        let entry = self.entries.get_mut(name)?;
        if let ScopeEntry::Variable(variable) = entry {
            variable.accessed = true;
        }
        Some(entry)
    }
}

impl Default for VariableScope {
    fn default() -> Self {
        Self::new()
    }
}
