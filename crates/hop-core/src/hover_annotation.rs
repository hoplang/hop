use crate::document::DocumentRange;
use crate::hop::typing::Type;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use std::fmt::{self, Display};

#[derive(Debug, Clone)]
pub enum HoverAnnotation {
    TypeName {
        typ: Type,
        type_name: TypeName,
        range: DocumentRange,
    },
    VarName {
        typ: Type,
        var_name: VarName,
        range: DocumentRange,
    },
    ArrayLength {
        range: DocumentRange,
    },
    ArrayIsEmpty {
        range: DocumentRange,
    },
    ArrayGet {
        range: DocumentRange,
    },
    ArrayEnumerate {
        range: DocumentRange,
    },
    ArrayConcat {
        range: DocumentRange,
    },
    ArraySlice {
        range: DocumentRange,
    },
    ArrayFilter {
        range: DocumentRange,
    },
    ArrayMap {
        range: DocumentRange,
    },
    ArrayAll {
        range: DocumentRange,
    },
    ArrayAny {
        range: DocumentRange,
    },
    ArrayFind {
        range: DocumentRange,
    },
    StringIsEmpty {
        range: DocumentRange,
    },
    IntToString {
        range: DocumentRange,
    },
    IntToFloat {
        range: DocumentRange,
    },
    IntIsMultipleOf {
        range: DocumentRange,
    },
    FloatToInt {
        range: DocumentRange,
    },
    OptionIsSome {
        range: DocumentRange,
    },
    OptionIsNone {
        range: DocumentRange,
    },
    OptionUnwrapOr {
        range: DocumentRange,
    },
    OptionMap {
        range: DocumentRange,
    },
    Join {
        range: DocumentRange,
    },
    Format {
        range: DocumentRange,
    },
    Asset {
        range: DocumentRange,
    },
}

impl HoverAnnotation {
    pub fn range(&self) -> &DocumentRange {
        match self {
            HoverAnnotation::TypeName { range, .. } => range,
            HoverAnnotation::VarName { range, .. } => range,
            HoverAnnotation::ArrayLength { range } => range,
            HoverAnnotation::ArrayIsEmpty { range } => range,
            HoverAnnotation::ArrayGet { range } => range,
            HoverAnnotation::ArrayEnumerate { range } => range,
            HoverAnnotation::ArrayConcat { range } => range,
            HoverAnnotation::ArraySlice { range } => range,
            HoverAnnotation::ArrayFilter { range } => range,
            HoverAnnotation::ArrayMap { range } => range,
            HoverAnnotation::ArrayAll { range } => range,
            HoverAnnotation::ArrayAny { range } => range,
            HoverAnnotation::ArrayFind { range } => range,
            HoverAnnotation::StringIsEmpty { range } => range,
            HoverAnnotation::IntToString { range } => range,
            HoverAnnotation::IntToFloat { range } => range,
            HoverAnnotation::IntIsMultipleOf { range } => range,
            HoverAnnotation::FloatToInt { range } => range,
            HoverAnnotation::OptionIsSome { range } => range,
            HoverAnnotation::OptionIsNone { range } => range,
            HoverAnnotation::OptionUnwrapOr { range } => range,
            HoverAnnotation::OptionMap { range } => range,
            HoverAnnotation::Join { range } => range,
            HoverAnnotation::Format { range } => range,
            HoverAnnotation::Asset { range } => range,
        }
    }
}

impl Display for HoverAnnotation {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            // Render as:
            // | ```
            // | var_name : type
            // | ```
            HoverAnnotation::VarName { var_name, typ, .. } => {
                write!(f, "```\n{} : {}\n```", var_name, typ)
            }
            // Render as:
            // | ```
            // | type_name : type
            // | ```
            HoverAnnotation::TypeName { type_name, typ, .. } => {
                write!(f, "```\n{} : {}\n```", type_name, typ)
            }
            HoverAnnotation::ArrayLength { .. } => format_builtin(
                f,
                "Array::len() -> Int",
                "Returns the number of elements in the array.",
            ),
            HoverAnnotation::ArrayIsEmpty { .. } => format_builtin(
                f,
                "Array::is_empty() -> Bool",
                "Returns `true` if the array is empty.",
            ),
            HoverAnnotation::ArrayGet { .. } => format_builtin(
                f,
                "Array::get(index: Int) -> Option[T]",
                "Returns the element at `index`, or `None` if `index` is negative or out of bounds.",
            ),
            HoverAnnotation::ArrayEnumerate { .. } => format_builtin(
                f,
                "Array::enumerate() -> Array[Tuple[Int, T]]",
                "Returns the elements paired with their indices, starting at 0.",
            ),
            HoverAnnotation::ArrayConcat { .. } => format_builtin(
                f,
                "Array::concat(other: Array[T]) -> Array[T]",
                "Returns the elements of the array followed by the elements of `other`.",
            ),
            HoverAnnotation::ArraySlice { .. } => format_builtin(
                f,
                "Array::slice(start: Int, end: Int) -> Array[T]",
                "Returns the elements from index `start` up to but not including index `end`. Both indices are clamped to the bounds of the array, and the result is empty if `start` is not less than `end`.",
            ),
            HoverAnnotation::ArrayFilter { .. } => format_builtin(
                f,
                "Array::filter(keep: Fn[T, Bool]) -> Array[T]",
                "Returns the elements for which `keep` returns `true`, in order.",
            ),
            HoverAnnotation::ArrayMap { .. } => format_builtin(
                f,
                "Array::map(f: Fn[T, U]) -> Array[U]",
                "Returns what `f` returns for each element, in order.",
            ),
            HoverAnnotation::ArrayAll { .. } => format_builtin(
                f,
                "Array::all(test: Fn[T, Bool]) -> Bool",
                "Returns `true` if `test` returns `true` for every element. Returns `true` for an empty array.",
            ),
            HoverAnnotation::ArrayAny { .. } => format_builtin(
                f,
                "Array::any(test: Fn[T, Bool]) -> Bool",
                "Returns `true` if `test` returns `true` for at least one element. Returns `false` for an empty array.",
            ),
            HoverAnnotation::ArrayFind { .. } => format_builtin(
                f,
                "Array::find(test: Fn[T, Bool]) -> Option[T]",
                "Returns `Some` of the first element for which `test` returns `true`, or `None` if there is no such element.",
            ),
            HoverAnnotation::StringIsEmpty { .. } => format_builtin(
                f,
                "String::is_empty() -> Bool",
                "Returns `true` if the string is empty.",
            ),
            HoverAnnotation::IntToString { .. } => format_builtin(
                f,
                "Int::to_string() -> String",
                "Returns the decimal representation of the integer.",
            ),
            HoverAnnotation::IntToFloat { .. } => format_builtin(
                f,
                "Int::to_float() -> Float",
                "Returns the same value as a float.",
            ),
            HoverAnnotation::IntIsMultipleOf { .. } => format_builtin(
                f,
                "Int::is_multiple_of(divisor: Int) -> Bool",
                "Returns `true` if the integer is a multiple of `divisor`. Only 0 is a multiple of 0.",
            ),
            HoverAnnotation::FloatToInt { .. } => format_builtin(
                f,
                "Float::to_int() -> Int",
                "Truncates toward zero and saturates at the `Int` bounds. `NaN` becomes `0`.",
            ),
            HoverAnnotation::OptionIsSome { .. } => format_builtin(
                f,
                "Option::is_some() -> Bool",
                "Returns `true` if the option contains a value.",
            ),
            HoverAnnotation::OptionIsNone { .. } => format_builtin(
                f,
                "Option::is_none() -> Bool",
                "Returns `true` if the option is `None`.",
            ),
            HoverAnnotation::OptionUnwrapOr { .. } => format_builtin(
                f,
                "Option::unwrap_or(default: T) -> T",
                "Returns the contained value, or `default` if the option is `None`.",
            ),
            HoverAnnotation::OptionMap { .. } => format_builtin(
                f,
                "Option::map(f: Fn[T, U]) -> Option[U]",
                "Returns `Some` of what `f` returns for the contained value, or `None` if the option is `None`.",
            ),
            HoverAnnotation::Join { .. } => format_builtin(
                f,
                "join!(String, ...) -> String",
                "Joins strings with spaces.",
            ),
            HoverAnnotation::Format { .. } => format_builtin(
                f,
                "format!(literal: String, ...) -> String",
                "Replaces each `{}` in the format string with the corresponding argument.",
            ),
            HoverAnnotation::Asset { .. } => format_builtin(
                f,
                "asset!(literal: String) -> String",
                "The path must start with `/`, which denotes the project root. \
                 Resolves to a content-hashed URL prefixed by \
                 `assets.production_prefix` in production builds.",
            ),
        }
    }
}

// Render as:
// | ```
// | signature
// | ```
// |
// | description
fn format_builtin(f: &mut fmt::Formatter<'_>, signature: &str, description: &str) -> fmt::Result {
    write!(f, "```\n{}\n```\n\n{}", signature, description)
}
