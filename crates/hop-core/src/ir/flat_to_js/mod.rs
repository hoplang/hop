mod analysis;
mod emit;
mod printer;
mod types;

pub use emit::{args_json, emit};

pub const RUNTIME: &str = include_str!("runtime.js");
