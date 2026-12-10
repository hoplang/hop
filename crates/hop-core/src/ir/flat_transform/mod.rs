mod callees;
mod eliminate_dead_bindings;
mod eliminate_unreachable_functions;
mod eliminate_unused_types;
pub mod freshener;
mod inline_function_calls;
mod perform_partial_evaluation;

pub use eliminate_dead_bindings::eliminate_dead_bindings;
pub use eliminate_unreachable_functions::eliminate_unreachable_functions;
pub use eliminate_unused_types::eliminate_unused_types;
pub use inline_function_calls::{InliningStrategy, inline_function_calls};
pub use perform_partial_evaluation::perform_partial_evaluation;
