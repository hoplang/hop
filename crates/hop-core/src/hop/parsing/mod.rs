mod parse;
mod parse_error;
mod parse_expr;
mod parse_helpers;
mod parse_markup;
mod parse_type;
mod parsed_expr;
mod parsed_markup;
mod parsed_module;
mod parsed_type;
mod token;
mod tokenize_expr;
mod tokenize_markup;
mod whitespace;

pub use parse::parse;
pub use parse_error::ParseError;
pub use parsed_expr::{
    ParsedArguments, ParsedBinaryOp, ParsedBlock, ParsedExpr, ParsedLambdaParameter,
    ParsedLetBinding, ParsedMatchArm, ParsedNamedArgument, ParsedPattern, ParsedStatement,
    ParsedUnaryOp, Precedence,
};
pub use parsed_markup::{ParsedAttribute, ParsedMarkup};
pub use parsed_module::{
    ParsedDeclaration, ParsedEnumDeclaration, ParsedEnumDeclarationVariant, ParsedFieldDeclaration,
    ParsedFunctionDeclaration, ParsedImplDeclaration, ParsedImportDeclaration, ParsedModule,
    ParsedPageDeclaration, ParsedParameter, ParsedRecordDeclaration, ParsedTypeParam,
};
pub use parsed_type::{Bound, ParsedModifier, ParsedRow, ParsedType};

#[cfg(test)]
mod source_generator;

#[cfg(test)]
pub use parse_expr::{parse_expr, parse_pattern};
#[cfg(test)]
pub use source_generator::random_source;
