mod analysis;
mod emit;
mod printer;
mod template;
mod types;

pub use emit::{args_json, emit};

const RUNTIME_IMPORT: &str = "import * as $ from \"./runtime.js\";";

pub const RUNTIME_MODULES: [(&str, &str); 4] = [
    ("signals.js", include_str!("runtime/signals.js")),
    ("scopes.js", include_str!("runtime/scopes.js")),
    ("hot_reload.js", include_str!("runtime/hot_reload.js")),
    ("runtime.js", include_str!("runtime/runtime.js")),
];

pub const PROBES_MODULE: (&str, &str) = ("probes.js", include_str!("runtime/probes.js"));
