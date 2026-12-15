use super::token::LangToken;
use crate::diagnostic::Diagnostic;
use crate::diagnostic_severity::DiagnosticSeverity;
use crate::document::{CheapString, DocumentRange};
use crate::symbols::attribute_name::InvalidAttributeNameError;
use crate::symbols::field_name::InvalidFieldNameError;
use crate::symbols::function_name::InvalidFunctionNameError;
use crate::symbols::module_name::InvalidModuleNameError;
use crate::symbols::type_name::InvalidTypeNameError;
use crate::symbols::var_name::{InvalidVarNameError, VarName};
use thiserror::Error;

/// Proof that a parse error has been recorded.
#[derive(Clone, Copy, Debug)]
#[must_use]
pub struct ErrorEmitted(());

pub trait Emit {
    /// Record a parse error, and return the proof that it was recorded.
    ///
    /// Calling this is the only way to obtain an [`ErrorEmitted`].
    fn emit(&mut self, kind: ParseErrorKind, range: DocumentRange) -> ErrorEmitted;
}

impl Emit for Vec<ParseError> {
    fn emit(&mut self, kind: ParseErrorKind, range: DocumentRange) -> ErrorEmitted {
        self.push(ParseError { kind, range });
        ErrorEmitted(())
    }
}

pub trait OrEmit<T> {
    fn or_emit(
        self,
        errors: &mut Vec<ParseError>,
        range: &DocumentRange,
    ) -> Result<T, ErrorEmitted>;
}

impl<T, E: Into<ParseErrorKind>> OrEmit<T> for Result<T, E> {
    fn or_emit(
        self,
        errors: &mut Vec<ParseError>,
        range: &DocumentRange,
    ) -> Result<T, ErrorEmitted> {
        self.map_err(|error| errors.emit(error.into(), range.clone()))
    }
}

#[derive(Debug, Clone)]
pub struct ParseError {
    kind: ParseErrorKind,
    range: DocumentRange,
}

impl ParseError {
    pub fn to_diagnostic(&self) -> Diagnostic {
        Diagnostic {
            message: self.kind.to_string(),
            range: self.range.clone(),
            severity: DiagnosticSeverity::Error,
        }
    }
}

#[derive(Debug, Clone, Error)]
pub enum ParseErrorKind {
    #[error("Unmatched </{tag}>")]
    UnmatchedClosingTag { tag: CheapString },

    #[error("Unclosed <{tag}>")]
    UnclosedTag { tag: CheapString },

    #[error("Unmatched </>")]
    UnmatchedClosingFragment {},

    #[error("Unclosed <>")]
    UnclosedFragment {},

    #[error("Function '{name}' has an empty body: a function body must be a single expression")]
    EmptyFunctionBody { name: CheapString },

    #[error("Unmatched {ch}")]
    UnmatchedCharacter { ch: char },

    #[error("A block must end with an expression")]
    BlockMissingTailExpression,

    #[error("let is only allowed inside a block: wrap the expression in braces")]
    LetOutsideBlock,

    #[error(
        "Comparison operators cannot be chained: combine the comparisons with && or parenthesize one of them"
    )]
    ChainedComparison,

    #[error("Ranges cannot be chained: parenthesize one of them")]
    ChainedRange,

    #[error("Invalid markup declaration")]
    InvalidMarkupDeclaration,

    #[error("<!doctype> declarations are not allowed: one is inserted automatically")]
    DoctypeNotAllowed,

    #[error("<{tag}> elements are not allowed")]
    ElementNotAllowed { tag: CheapString },

    #[error("Unterminated comment")]
    UnterminatedComment,

    #[error("A markup comment can only appear in markup content: use // instead")]
    MarkupCommentOutsideMarkup,

    #[error("Expected quoted attribute value or expression")]
    ExpectedQuotedAttributeValue,

    #[error("Single-quoted attribute values are not supported: use double quotes")]
    SingleQuotedAttributeValue,

    #[error("Unterminated opening tag")]
    UnterminatedOpeningTag,

    #[error("Missing variable name for spread")]
    MissingVariableNameForSpread,

    #[error("Unterminated closing tag")]
    UnterminatedClosingTag,

    #[error("Unterminated tag start")]
    UnterminatedTagStart,

    #[error(
        "Unexpected expression on <{tag_name}>: use attribute syntax instead (e.g. attr={{value}})"
    )]
    UnexpectedTagExpression { tag_name: CheapString },

    #[error("'pub' is not allowed here")]
    UnexpectedPubKeyword,

    #[error("Unknown bound '{name}'")]
    UnknownBound { name: CheapString },

    #[error("Unexpected end of expression")]
    UnexpectedEof,

    #[error("Unterminated string literal")]
    UnterminatedStringLiteral,

    #[error("Unmatched '{token}'")]
    UnmatchedToken { token: LangToken },

    #[error("{0}")]
    InvalidVariableName(#[from] InvalidVarNameError),

    #[error("{0}")]
    InvalidFieldName(#[from] InvalidFieldNameError),

    #[error("{0}")]
    InvalidAttributeName(#[from] InvalidAttributeNameError),

    #[error("Expected token '{expected}' but got '{actual}'")]
    ExpectedTokenButGot {
        expected: LangToken,
        actual: LangToken,
    },

    #[error("Expected token '{expected}' but got end of file")]
    ExpectedTokenButGotEof { expected: LangToken },

    #[error("Unexpected token '{token}'")]
    UnexpectedToken { token: LangToken },

    #[error("Unexpected character: '{ch}'")]
    UnexpectedCharacter { ch: char },

    #[error("Expected identifier but got '{actual}'")]
    ExpectedIdentifierButGot { actual: LangToken },

    #[error("Duplicate field '{name}'")]
    DuplicateField { name: CheapString },

    #[error("Duplicate variant '{name}'")]
    DuplicateVariant { name: CheapString },

    #[error("Expected type name but got '{actual}'")]
    ExpectedTypeNameButGot { actual: LangToken },

    #[error("Expected type name but got end of file")]
    ExpectedTypeNameButGotEof,

    #[error("Expected a row such as Params[F] or HtmlInputParams but got '{actual}'")]
    ExpectedRowButGot { actual: LangToken },

    #[error("Expected a row such as Params[F] or HtmlInputParams but got end of file")]
    ExpectedRowButGotEof,

    #[error("Row {name} is not defined")]
    UndefinedRow { name: CheapString },

    #[error("Omit[] starts with the row to omit names from")]
    OmitWithoutRow,

    #[error("Omit[] needs at least one name after the row")]
    OmitWithoutNames,

    #[error("A name in Omit[] is written as a string, as in \"class\"")]
    OmitNameNotQuoted,

    #[error("{keyword}[] has no result type: the last type in the brackets is the result")]
    FunctionTypeWithoutResult { keyword: LangToken },

    #[error("Invalid number format")]
    InvalidNumberFormat,

    #[error("Integer literal is out of range for Int (-2147483648 to 2147483647)")]
    IntLiteralOutOfRange,

    #[error("{0}")]
    InvalidTypeName(#[from] InvalidTypeNameError),

    #[error("{0}")]
    InvalidFunctionName(#[from] InvalidFunctionNameError),

    #[error("{0}")]
    InvalidModuleName(#[from] InvalidModuleNameError),

    #[error("Expected identifier after '::'")]
    ExpectedIdentifierAfterColonColon,

    #[error("Expected module path after 'import'")]
    ExpectedModulePath,

    #[error("Import path must have at least two segments: module::Name")]
    ImportPathTooShort,

    #[error("Optional parameters are not allowed on pages")]
    OptionalParamNotAllowedOnPage,

    #[error("Optional parameter '{name}' requires a fallback value")]
    OptionalParamWithoutFallback { name: VarName },

    #[error("Parameter '{name}' has a fallback value and must be optional: write '{name}?'")]
    FallbackOnRequiredParam { name: VarName },

    #[error("Expected a 'fn body() -> Html' member")]
    ExpectedPageBodyBlock,

    #[error("Expected 'fn head' or 'fn body'")]
    ExpectedPageMember,

    #[error("Unknown page member '{name}': expected 'head' or 'body'")]
    UnknownPageMember { name: CheapString },

    #[error("Duplicate page member '{name}'")]
    DuplicatePageMember { name: CheapString },

    #[error("Page member '{name}' cannot have parameters")]
    PageMemberHasParameters { name: CheapString },

    #[error("Page member '{name}' must return Html")]
    PageMemberMustReturnHtml { name: CheapString },

    #[error("Rest parameters are not allowed on pages")]
    RestParamNotAllowedOnPage,

    #[error("Expected a function declaration")]
    ExpectedImplMember,

    #[error("Associated function '{name}' must be snake_case")]
    AssociatedFunctionNotSnakeCase { name: CheapString },

    #[error("Test functions are not allowed in an impl block")]
    TestFunctionInImpl,

    #[error("Rest parameters are not allowed on associated functions")]
    RestParamNotAllowedInImpl,

    #[error("'self' is only allowed on functions in an impl block")]
    SelfOutsideImpl,

    #[error("'self' must be the first parameter")]
    SelfMustBeFirst,

    #[error("Spread is not allowed in a call of an associated function")]
    SpreadNotAllowedInAssociatedCall,

    #[error("Arguments must either all be named or all be positional")]
    MixedNamedAndPositionalArguments,

    #[error("Function '{name}' is missing a return type annotation")]
    FunctionMissingReturnTypeAnnotation { name: CheapString },

    #[error("Unknown element <{tag}>")]
    UnknownHtmlElement { tag: CheapString },

    #[error("Rest parameter must be the last parameter")]
    RestParamMustBeLast,

    #[error("At most one rest parameter is allowed")]
    DuplicateRestParam,

    #[error("At most one spread is allowed in a record expression")]
    DuplicateSpreadInRecord,

    #[error("Spread is not allowed in an enum expression")]
    SpreadNotAllowedInEnum,

    #[error("A record or enum expression is not allowed here: surround it with parentheses")]
    RecordNotAllowedHere,
}
