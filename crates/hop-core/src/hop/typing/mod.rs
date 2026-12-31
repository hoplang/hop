mod compile_match;
mod context;
mod export;
mod match_types;
mod prelude;
mod resolve_type;
mod rest_spread;
mod surroundings;
mod r#type;
mod type_env;
mod type_error;
mod type_registry;
mod typecheck;
mod typecheck_call;
mod typecheck_expr;
mod typecheck_lambda;
mod typecheck_macro;
mod typecheck_markup;
mod typecheck_match;
mod typecheck_pattern;
mod typed_expr;
mod typed_module;
mod typed_pattern;
mod variable_scope;

pub use compile_match::CaseVar;
pub use compile_match::{Decision, FieldBinding, Variable, compile_decision_tree};
pub use export::Export;
pub use match_types::{MatchTypes, TypeShape};
pub use prelude::PRELUDE_SOURCE;
pub use r#type::{ComparableType, DataType, Modifier, NumericType, Type, TypeHead};
pub use type_error::TypeError;
pub use type_registry::{RecordField, ResolvedType, TypeRegistry};
pub use typecheck::typecheck;
pub use typed_expr::{
    CallArg, TypedAttribute, TypedAttrs, TypedExpr, TypedLetBinding, TypedRecordUpdateField,
    TypedStatement,
};
pub use typed_module::{
    TypedFunctionDeclaration, TypedModule, TypedPageDeclaration, TypedPageMember, TypedParameter,
};
pub use typed_pattern::{Constructor, Literal, Pattern, PatternField, TypedPattern};

#[cfg(test)]
mod test_module_builder;
#[cfg(test)]
mod type_registry_builder;

pub use compile_match::compile_arms;
#[cfg(test)]
pub use type_registry_builder::Ty;
