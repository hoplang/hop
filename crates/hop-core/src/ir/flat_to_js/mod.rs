mod analysis;
mod emit;
mod printer;
mod template;
mod types;

pub use emit::{args_json, emit};

pub const RUNTIME_SCRIPT: &str = concat!(
    "const $ = (() => {\n",
    include_str!("runtime.js"),
    "\nreturn $;\n})();\n"
);
