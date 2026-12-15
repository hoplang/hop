use crate::diagnostic::Diagnostic;
use crate::diagnostic_severity::DiagnosticSeverity;
use crate::document::{CheapString, DocumentRange};
use crate::hop::typing::surroundings::{Position, RepeatedBody};
use crate::hop::typing::{DataType, Type, TypeHead, TypedPattern};
use crate::html::HtmlElementKind;
use crate::root_relative_path::RootRelativePathError;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::module_name::ModuleName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::fmt::{self, Display};
use thiserror::Error;

#[derive(Debug, Clone)]
pub struct TypeError {
    kind: TypeErrorKind,
    range: DocumentRange,
}

impl TypeError {
    pub fn new(kind: TypeErrorKind, range: DocumentRange) -> Self {
        TypeError { kind, range }
    }

    pub fn import_cycle(
        importer_module: &str,
        imported_module: &str,
        cycle: &[String],
        range: DocumentRange,
    ) -> Self {
        let cycle_display = if let Some(first) = cycle.first() {
            format!("{} → {}", cycle.join(" → "), first)
        } else {
            cycle.join(" → ")
        };

        TypeError::new(
            TypeErrorKind::ImportCycle {
                importer_module: importer_module.to_string(),
                imported_module: imported_module.to_string(),
                cycle_display,
            },
            range,
        )
    }

    pub fn severity(&self) -> DiagnosticSeverity {
        self.kind.severity()
    }

    pub fn to_diagnostic(&self) -> Diagnostic {
        Diagnostic {
            message: self.kind.to_string(),
            range: self.range.clone(),
            severity: self.kind.severity(),
        }
    }
}

#[derive(Debug, Clone, Error)]
pub enum TypeErrorKind {
    #[error("Module {module} does not declare {name}")]
    UndeclaredName {
        module: ModuleName,
        name: CheapString,
    },

    #[error("{name} from module {module} is not public")]
    NotPublic {
        module: ModuleName,
        name: CheapString,
    },

    #[error("Module {module} was not found")]
    ModuleNotFound { module: ModuleName },

    #[error("Unused variable {var_name}")]
    UnusedVariable { var_name: VarName },

    #[error("<{tag}> is a void element and cannot have an end tag")]
    VoidElementWithEndTag { tag: CheapString },

    #[error("Unused import '{import_name}'")]
    UnusedImport { import_name: CheapString },

    #[error(
        "Import cycle: {importer_module} imports from {imported_module} which creates a dependency cycle: {cycle_display}"
    )]
    ImportCycle {
        importer_module: String,
        imported_module: String,
        cycle_display: String,
    },

    #[error("Function {name} requires arguments: {args}")]
    MissingArguments { name: FunctionName, args: String },

    #[error("The row of the rest parameter of {name} depends on itself")]
    RestRowCycle { name: FunctionName },

    #[error("{name} is not a function")]
    ParamsOfNonFunction { name: FunctionName },

    #[error("Params of the generic function {name} is not supported")]
    ParamsOfGenericFunction { name: FunctionName },

    #[error("{row} has no parameter '{name}'")]
    OmitNameNotInRow { name: AttributeName, row: String },

    #[error("Parameter {name} is also a parameter of the rest, omit it: {suggestion}")]
    DeclaredParamInRest { name: VarName, suggestion: String },

    #[error(
        "The rest has the parameters of {rest} but is spread into {target}, write {suggestion}"
    )]
    RestSpreadIntoOtherBase {
        rest: Target,
        target: Target,
        suggestion: String,
    },

    #[error("'{name}' is written here and is also in the rest, omit it: {suggestion}")]
    WrittenAndInRest {
        name: AttributeName,
        suggestion: String,
    },

    #[error("Function {function} declares rest parameter '{name}' but never spreads it")]
    RestNeverSpread {
        function: FunctionName,
        name: VarName,
    },

    #[error("Rest parameter '{name}' is spread more than once")]
    RestSpreadMoreThanOnce { name: VarName },

    #[error("Spread '...{name}' does not refer to a declared rest parameter")]
    SpreadNotDeclaredRest { name: VarName },

    #[error("Fallback values must be constant")]
    FallbackValueMustBeConstant,

    #[error("{typ} is not allowed in page parameters")]
    NotAllowedInPageParameter { typ: Type },

    #[error("Html is not allowed inside another type")]
    HtmlInsideType,

    // Named types print without their module, so two different types can
    // print the same.
    #[error(
        "Expected {expected} got {found}{}",
        if expected != found && expected.to_string() == found.to_string() {
            " (these are different types with the same name)"
        } else {
            ""
        }
    )]
    TypeMismatch {
        context: TypeMismatchContext,
        expected: Type,
        found: Type,
    },

    #[error("Expected Array[...] got {found}")]
    IterateeTypeMismatch { found: Type },

    #[error("Expected String or Html got {found}")]
    InterpolationTypeMismatch { found: Type },

    #[error("Expected Int or Float got {found}")]
    NumericNegationTypeMismatch { found: Type },

    #[error("Pattern does not match type {expected}")]
    PatternTypeMismatch { expected: Type },

    #[error(
        "Attribute '{attr}' needs a value{}",
        match expected {
            Type::Data(DataType::Bool) => format!(", such as {attr}={{true}}"),
            Type::Data(DataType::String) => format!(", such as {attr}=\"\""),
            _ => String::new(),
        }
    )]
    AttributeWithoutValue { attr: String, expected: Type },

    #[error("Undefined variable: {name}")]
    UndefinedVariable { name: VarName },

    #[error("Field '{field}' not found in record '{type_name}'")]
    FieldNotFoundInRecord {
        field: FieldName,
        type_name: TypeName,
    },

    #[error("{typ} can not be used as a record")]
    CannotUseAsRecord { typ: Type },

    #[error("Cannot infer type of []")]
    CannotInferEmptyArrayType,

    #[error("Cannot infer type of None")]
    CannotInferNoneType,

    #[error("Type {t} is not comparable")]
    TypeIsNotComparable { t: Type },

    #[error("Type {t} can not be compared for equality{reason}")]
    TypeIsNotEquatable { t: Type, reason: String },

    #[error("Cannot add values of incompatible types: {left_type} + {right_type}")]
    IncompatibleTypesForAddition { left_type: Type, right_type: Type },

    #[error("Cannot subtract values of incompatible types: {left_type} - {right_type}")]
    IncompatibleTypesForSubtraction { left_type: Type, right_type: Type },

    #[error("Cannot multiply values of incompatible types: {left_type} * {right_type}")]
    IncompatibleTypesForMultiplication { left_type: Type, right_type: Type },

    #[error("Cannot divide values of incompatible types: {left_type} / {right_type}")]
    IncompatibleTypesForDivision { left_type: Type, right_type: Type },

    #[error("Cannot take the remainder of {left_type} % {right_type}, only Int % Int is supported")]
    IncompatibleTypesForRemainder { left_type: Type, right_type: Type },

    #[error("Type '{type_name}' is not defined")]
    UndefinedType { type_name: TypeName },

    #[error("'{name}' is a function and cannot be used as a type")]
    FunctionUsedAsType { name: TypeName },

    #[error("'{name}' is a page and cannot be used as a type")]
    PageUsedAsType { name: TypeName },

    #[error("Record '{type_name}' is missing fields: {}", missing_fields.iter().map(|s| s.as_str()).collect::<Vec<_>>().join(", "))]
    RecordMissingFields {
        type_name: TypeName,
        missing_fields: Vec<FieldName>,
    },

    #[error("Unknown field '{field_name}' in record '{type_name}'")]
    RecordUnknownField {
        field_name: FieldName,
        type_name: TypeName,
    },

    #[error("Duplicate field '{field_name}' in record '{type_name}'")]
    RecordDuplicateField {
        field_name: FieldName,
        type_name: TypeName,
    },

    #[error("Variant '{variant_name}' is not defined in enum '{type_name}'")]
    UndefinedEnumVariant {
        type_name: TypeName,
        variant_name: TypeName,
    },

    #[error("Enum variant '{type_name}::{variant_name}' is missing fields: {}", missing_fields.iter().map(|s| s.as_str()).collect::<Vec<_>>().join(", "))]
    EnumVariantMissingFields {
        type_name: TypeName,
        variant_name: TypeName,
        missing_fields: Vec<FieldName>,
    },

    #[error("Unknown field '{field_name}' in enum variant '{type_name}::{variant_name}'")]
    EnumVariantUnknownField {
        type_name: TypeName,
        variant_name: TypeName,
        field_name: FieldName,
    },

    #[error("Duplicate field '{field_name}' in enum variant '{type_name}::{variant_name}'")]
    EnumVariantDuplicateField {
        type_name: TypeName,
        variant_name: TypeName,
        field_name: FieldName,
    },

    #[error("Match is not implemented for type {found}")]
    MatchNotImplementedForType { found: Type },

    #[error("Missing pattern(s) {}", patterns.join(", "))]
    MatchMissingPattern { patterns: Vec<String> },

    #[error("Unreachable pattern {pattern}")]
    MatchUnreachablePattern { pattern: Box<TypedPattern> },

    #[error("Match expression must have at least one arm")]
    MatchNoArms,

    #[error("Useless match expression: does not branch or bind any variables")]
    MatchUseless,

    #[error("Variable {name} is already defined")]
    VariableAlreadyDefined { name: VarName },

    #[error("Html value {name} is used more than once")]
    HtmlUsedAgain { name: VarName },

    #[error("Html value {name} is bound outside the {body} it is used in")]
    HtmlUsedOutside { name: VarName, body: RepeatedBody },

    #[error("Variable {name} is bound more than once in the pattern")]
    DuplicatePatternBinding { name: VarName },

    #[error("Duplicate parameter '{name}'")]
    DuplicateParameter { name: VarName },

    #[error("{name} is already defined")]
    NameIsAlreadyDefined { name: CheapString },

    #[error("Method '{method}' is not available on type {typ}")]
    MethodNotAvailable { method: FieldName, typ: Type },

    #[error("Invalid escape sequence '\\{ch}'")]
    InvalidEscapeSequence { ch: char },

    #[error("Invalid character reference '{reference}'")]
    InvalidCharacterReference { reference: String },

    #[error("Unknown macro '{name}'")]
    UnknownMacro { name: CheapString },

    #[error("asset! takes exactly one argument, got {actual}")]
    AssetMacroArity { actual: usize },

    #[error("asset! argument must be a string literal")]
    AssetMacroNonLiteralArg,

    #[error("invalid asset! path: {source}")]
    InvalidAssetPath { source: RootRelativePathError },

    #[error("format! requires a string literal as its first argument")]
    FormatMacroNonLiteralTemplate,

    #[error("format! only supports '{{}}' placeholders")]
    FormatMacroInvalidPlaceholder,

    #[error("format! expects {expected} argument(s) for the format string, got {found}")]
    FormatMacroArity { expected: usize, found: usize },

    #[error("format! arguments must be String or Int, got {found}")]
    FormatMacroUnsupportedArgument { found: Type },

    #[error("Function {name} is not defined")]
    UndefinedFunction { name: FunctionName },

    #[error("Function {name} is missing its {{ ... }} block")]
    FunctionWithoutBody { name: FunctionName },

    #[error("{typ} is declared in another module and cannot have an impl here")]
    ImplOfForeignType { typ: DataType },

    #[error("{typ} cannot have an impl")]
    ImplOfUnnamedType { typ: DataType },

    #[error("An impl cannot declare type parameters")]
    ImplWithTypeParameters,

    #[error("Type parameter {name} must appear in the type of a required parameter")]
    TypeParameterNotInRequiredParameter { name: TypeName },

    #[error("Parameter '{name}' has a type parameter in its type and cannot have a fallback value")]
    FallbackOfGenericParameter { name: VarName },

    #[error("{name} is a type parameter and has no associated functions")]
    AssociatedFunctionOfTypeParameter { name: TypeName },

    #[error(
        "{callee} is called with {argument} for its type parameter {param} in a recursion, so the type would grow without end"
    )]
    RecursionGrowsTypeArgument {
        callee: FunctionName,
        param: TypeName,
        argument: DataType,
    },

    #[error("{owner} has no associated function {name}")]
    UndefinedAssociatedFunction { owner: TypeHead, name: FunctionName },

    #[error("{owner}::{name} is not public")]
    AssociatedFunctionNotPublic { owner: TypeHead, name: FunctionName },

    #[error("{owner}::{name} is not a method: call it as {owner}::{name}(...)")]
    NotAMethod { owner: TypeHead, name: FunctionName },

    #[error("{owner}::{name} is a method: call it on a {owner} as value.{name}(...)")]
    MethodCalledAsAssociatedFunction { owner: TypeHead, name: FunctionName },

    #[error("Variable {name} is not a function")]
    NotAFunction { name: FunctionName },

    #[error("Function {name} takes its arguments by position")]
    NamedArgumentsToFunctionValue { name: VarName },

    #[error("The type of parameter {name} cannot be inferred")]
    LambdaParameterNeedsType { name: String },

    #[error("Expected a lambda with {expected} parameter(s), found {found}")]
    LambdaParameterCountMismatch { expected: usize, found: usize },

    #[error("Function {name} cannot be used as a value")]
    FunctionUsedAsValue { name: VarName },

    #[error("Function {name} expects {expected} argument(s), got {found}")]
    FunctionArgumentCountMismatch {
        name: FunctionName,
        expected: String,
        found: usize,
    },

    #[error(
        "{}",
        match target {
            Target::Element(element) => {
                format!("<{}> does not accept attribute '{name}'", element.as_str())
            }
            Target::Function(function) => {
                format!("Function {function} does not accept argument '{name}'")
            }
        }
    )]
    DoesNotAccept { target: Target, name: AttributeName },

    #[error(
        "{}",
        match target {
            Target::Element(_) => format!("Duplicate attribute '{name}'"),
            Target::Function(_) => format!("Argument '{name}' is supplied more than once"),
        }
    )]
    DuplicateName { target: Target, name: AttributeName },

    #[error(
        "{}",
        match position {
            Position::PureFn => "state! needs a state fn",
            Position::MutFn => "state! in a mut fn",
            Position::TestFn => "state! in a test fn",
            Position::InitialValue => "state! in an initial value",
            Position::Key => "state! in a key",
        }
    )]
    StateMacroNotAllowed { position: Position },

    #[error(
        "{}",
        match position {
            Position::PureFn => "Markup needs a function that returns Html",
            Position::MutFn => "Markup in a mut fn",
            Position::TestFn => "Markup in a test fn",
            Position::InitialValue => "Markup in an initial value",
            Position::Key => "Markup in a key",
        }
    )]
    MarkupNotAllowed { position: Position },

    #[error("state! cannot hold {typ}")]
    StateMacroNotData { typ: Type },

    #[error("state! takes exactly one argument, got {actual}")]
    StateMacroArity { actual: usize },

    #[error(
        "{}",
        match position {
            Position::PureFn => "interval! needs a state fn",
            Position::MutFn => "interval! in a mut fn",
            Position::TestFn => "interval! in a test fn",
            Position::InitialValue => "interval! in an initial value",
            Position::Key => "interval! in a key",
        }
    )]
    IntervalMacroNotAllowed { position: Position },

    #[error("interval! takes exactly two arguments, got {actual}")]
    IntervalMacroArity { actual: usize },

    #[error("A let pattern must match every value")]
    LetPatternRefutable,

    #[error("A for pattern must match every value")]
    ForPatternRefutable,

    #[error("A parameter pattern must match every value")]
    LambdaPatternRefutable,

    #[error("A let must bind a name")]
    LetBindsNothing,

    #[error(
        "{}",
        match position {
            Position::PureFn => "State fn called from a non-state fn",
            Position::MutFn => "State fn called from a mut fn",
            Position::TestFn => "State fn called from a test fn",
            Position::InitialValue => "State fn called in an initial value",
            Position::Key => "State fn called in a key",
        }
    )]
    StateCallNotAllowed { position: Position },

    #[error(
        "{}",
        match position {
            Position::PureFn => "A function that returns Html called from one that does not",
            Position::MutFn => "A function that returns Html called from a mut fn",
            Position::TestFn => "A function that returns Html called from a test fn",
            Position::InitialValue => "A function that returns Html called in an initial value",
            Position::Key => "A function that returns Html called in a key",
        }
    )]
    HtmlCallNotAllowed { position: Position },

    #[error("This statement has no effect here")]
    StatementWithoutEffect,

    #[error("A test fn must return Tuple[]")]
    TestReturnType,

    #[error("Call to a test fn from outside a test fn")]
    TestCallOutsideTest,

    #[error("{name}! needs a test fn")]
    AssertMacroNotAllowed { name: CheapString },

    #[error("assert! takes exactly one argument, got {actual}")]
    AssertMacroArity { actual: usize },

    #[error("assert_eq! takes exactly two arguments, got {actual}")]
    AssertEqMacroArity { actual: usize },

    #[error("Call to a mut fn from a non-mut fn")]
    MutCallOutsideMut,

    #[error("A mut lambda can only be constructed inside a state fn")]
    MutLambdaOutsideStateFn,

    #[error("A state lambda can only be constructed inside a state fn")]
    StateLambdaOutsideStateFn,

    #[error("A mut fn can not return {result}")]
    MutFunctionReturnsNonData { result: Type },

    #[error("Expected Int or String got {found}")]
    KeyTypeMismatch { found: Type },
}

/// What a name is supplied to: an element takes it as an attribute and a
/// function as an argument.
#[derive(Debug, Clone, PartialEq)]
pub enum Target {
    Element(HtmlElementKind),
    Function(FunctionName),
}

impl Display for Target {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Target::Element(element) => write!(f, "<{}>", element.as_str()),
            Target::Function(function) => write!(f, "{function}"),
        }
    }
}

/// Where a [`TypeErrorKind::TypeMismatch`] was found.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TypeMismatchContext {
    /// The fallback value of an optional parameter.
    FallbackValue,
    /// The value of a let binding with a declared type.
    LetBinding,
    /// The body of a match arm, compared to the earlier arms.
    MatchArm,
    /// The start or end of a range.
    RangeBound,
    /// The body of a for loop.
    ForBody,
    /// The value of an element attribute.
    Attribute,
    /// An element of an array expression, compared to the first element.
    ArrayElement,
    /// The operand of a boolean negation.
    BoolNegation,
    /// An operand of a logical and.
    LogicalAnd,
    /// An operand of a logical or.
    LogicalOr,
    /// The value of a field in a record expression.
    RecordField,
    /// The value of a field in an enum expression.
    EnumVariantField,
    /// The subject of a record spread.
    RecordSpread,
    /// The body of a function, compared to its return type.
    FunctionBody,
    /// An argument of a macro.
    MacroArgument,
    /// An argument of a function call.
    FunctionArgument,
    Equality,
    Comparison,
}

impl TypeErrorKind {
    pub fn severity(&self) -> DiagnosticSeverity {
        match self {
            TypeErrorKind::UnusedVariable { .. } | TypeErrorKind::UnusedImport { .. } => {
                DiagnosticSeverity::Warning
            }
            _ => DiagnosticSeverity::Error,
        }
    }
}
