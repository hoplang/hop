mod assertion_id;
mod document_shell;
mod entrypoint_id;
mod flat_html_element;
mod flat_optimizer;
pub mod flat_program;
mod flat_to_writer;
mod flat_transform;
pub mod flat_type;
pub mod flat_type_declarations;
mod function_id;
mod ir_binder;
pub mod ir_binding;
mod ir_block;
mod ir_data_op;
mod ir_function;
mod ir_lambda;
pub mod ir_page;
pub mod ir_parameter;
pub mod ir_test;
mod lambda_id;
mod marker_kind;
mod typed_to_flat;
mod value_id;
pub mod wire_format;
pub mod writer_program;
mod writer_switch;
pub mod writer_type;

#[cfg(test)]
pub(crate) mod browser;
#[cfg(test)]
pub mod flat_program_builder;
#[cfg(test)]
pub mod flat_program_generator;
pub mod flat_to_js;
#[cfg(test)]
pub mod flat_type_declarations_builder;
pub mod flat_typecheck;
#[cfg(test)]
pub(crate) mod frontend_reference;

pub mod runtime;
mod transpile;

pub use document_shell::{DocumentShell, IslandInjection};
pub use flat_optimizer::optimize_flat;
pub use flat_to_writer::flat_to_writer;
pub use flat_transform::{
    InlineCandidate, erase_islands, inline_function_calls, insert_html_markers,
};
pub use transpile::transpile;
#[cfg(test)]
pub(crate) use transpile::{RustTranspiler, TsTranspiler};
pub use typed_to_flat::typed_to_flat;
