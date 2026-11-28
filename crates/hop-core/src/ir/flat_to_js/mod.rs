mod analysis;
mod emit;
mod printer;
mod types;

pub use emit::emit;

pub const RUNTIME: &str = include_str!("runtime.js");
