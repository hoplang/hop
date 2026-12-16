use super::rust::RustTranspiler;
use super::transpiler::Transpiler;
use super::ts::TsTranspiler;
use crate::ir::writer_program::WriterProgram;
use crate::target_language::TargetLanguage;

pub fn transpile(target: TargetLanguage, program: &WriterProgram) -> String {
    match target {
        TargetLanguage::Typescript => TsTranspiler::new().transpile_program(program),
        TargetLanguage::Rust => RustTranspiler::new().transpile_program(program),
    }
}
