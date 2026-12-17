mod analysis;
mod emit;
mod islands;
pub(crate) mod printer;
mod release;
mod template;
mod types;

#[cfg(test)]
pub(crate) use emit::data_op;
pub use emit::emit;
pub(crate) use emit::js_string;
pub use islands::{island_module, island_program};
pub use release::{RELEASE_RUNTIME_SPECIFIER, release_module, release_runtime};

use crate::ir::InlineCandidate;
use crate::ir::flat_type::{FlatType, IrModifier};

pub fn should_inline(candidate: &InlineCandidate<'_>) -> bool {
    let function = candidate.function;
    function.modifier == IrModifier::Pure
        && matches!(function.return_type, FlatType::Data(_))
        && (candidate.call_sites <= 1 || candidate.size <= 1)
}

const RUNTIME_IMPORT: &str = "import * as $ from \"./runtime.js\";";

pub const RUNTIME_MODULES: [(&str, &str); 4] = [
    ("stdlib.js", include_str!("runtime/stdlib.js")),
    ("signals.js", include_str!("runtime/signals.js")),
    ("scopes.js", include_str!("runtime/scopes.js")),
    ("runtime.js", include_str!("runtime/runtime.js")),
];

pub const PROBES_MODULE: (&str, &str) = ("probes.js", include_str!("runtime/probes.js"));
