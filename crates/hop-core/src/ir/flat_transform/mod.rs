mod callees;
mod eliminate_dead_bindings;
mod eliminate_unreachable_functions;
mod eliminate_unused_types;
mod erase_islands;
pub mod freshener;
mod inline_function_calls;
mod insert_html_markers;
mod perform_partial_evaluation;

pub use callees::reachable_functions_and_lambdas;
pub use eliminate_dead_bindings::eliminate_dead_bindings;
pub use eliminate_unreachable_functions::eliminate_unreachable_functions;
pub use eliminate_unused_types::eliminate_unused_types;
pub use erase_islands::erase_islands;
pub use inline_function_calls::{InlineCandidate, inline_function_calls};
pub use insert_html_markers::insert_html_markers;
pub use perform_partial_evaluation::perform_partial_evaluation;
