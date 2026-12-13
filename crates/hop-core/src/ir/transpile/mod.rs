mod core;
mod rust;
mod transpiler;
mod ts;

use pretty::{Arena, DocBuilder};

pub use core::transpile;
#[cfg(test)]
pub(crate) use rust::RustTranspiler;
#[cfg(test)]
pub(crate) use ts::TsTranspiler;

type Doc<'a> = DocBuilder<'a, Arena<'a>>;
