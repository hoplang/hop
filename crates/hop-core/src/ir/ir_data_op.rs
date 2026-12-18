use crate::document::CheapString;
use crate::hop::typing::{ComparableType, NumericType};
use crate::ir::flat_type::FlatDataType;
use crate::ir::value_id::ValueId;
use crate::symbols::field_name::FieldName;
use crate::symbols::type_name::TypeName;

#[derive(Debug, Clone)]
pub enum IrDataOp {
    StringLiteral(CheapString),
    IntLiteral(i32),
    FloatLiteral(f64),
    BoolLiteral(bool),
    Array(Vec<ValueId>),
    Tuple(Vec<ValueId>),
    Record(Vec<(FieldName, ValueId)>),
    Enum(TypeName, Vec<(FieldName, ValueId)>),
    OptionSome(ValueId),
    OptionNone,
    StringConcat(Vec<ValueId>),
    StringContains(ValueId, ValueId),
    StringStartsWith(ValueId, ValueId),
    StringEndsWith(ValueId, ValueId),
    StringEncodeUriComponent(ValueId),
    StringLength(ValueId),
    StringSlice(ValueId, ValueId, ValueId),
    /// `(T, T) -> T` for the `T` it stores.
    NumericAdd(NumericType, ValueId, ValueId),
    /// `(T, T) -> T` for the `T` it stores.
    NumericSubtract(NumericType, ValueId, ValueId),
    /// `(T, T) -> T` for the `T` it stores.
    NumericMultiply(NumericType, ValueId, ValueId),
    NumericDivide(NumericType, ValueId, ValueId),
    IntRemainder(ValueId, ValueId),
    /// `(T, T) -> Bool` for the `T` it stores.
    Equals(FlatDataType, ValueId, ValueId),
    /// `(T, T) -> Bool` for the `T` it stores.
    LessThan(ComparableType, ValueId, ValueId),
    /// `(T, T) -> Bool` for the `T` it stores.
    LessThanOrEqual(ComparableType, ValueId, ValueId),
    /// Produce an Array of the Ints from the first to the second inclusive, in
    /// increasing order, which is empty when the first is greater than the
    /// second.
    /// `(Int, Int) -> Array[Int]`.
    ArrayFromRangeInclusive(ValueId, ValueId),
    ArrayFromRange(ValueId, ValueId),
    /// `T -> T` for the `T` it stores.
    NumericNegation(NumericType, ValueId),
    /// `Bool -> Bool`.
    BoolNegation(ValueId),
    /// `Array[T] -> Int`.
    ArrayLength(ValueId),
    /// `Array[T] -> Bool`.
    ArrayIsEmpty(ValueId),
    /// `(Array[T], Int) -> Option[T]`.
    ArrayGet(ValueId, ValueId),
    ArrayConcat(ValueId, ValueId),
    ArraySlice(ValueId, ValueId, ValueId),
    /// `Array[T] -> Array[Tuple[Int, T]]`.
    ArrayEnumerate(ValueId),
    /// `Int -> String`.
    IntToString(ValueId),
    UrlFilter(ValueId),
    /// Saturates at the i32 bounds and maps NaN to 0.
    /// `Float -> Int`.
    FloatToInt(ValueId),
    /// `Int -> Float`.
    IntToFloat(ValueId),
    FieldAccess(ValueId, FieldName),
    TupleIndex(ValueId, usize),
}

impl IrDataOp {
    pub fn for_each_operand(&self, f: &mut impl FnMut(ValueId)) {
        match self {
            IrDataOp::StringLiteral(_)
            | IrDataOp::IntLiteral(_)
            | IrDataOp::FloatLiteral(_)
            | IrDataOp::BoolLiteral(_)
            | IrDataOp::OptionNone => {}

            IrDataOp::FieldAccess(name, _)
            | IrDataOp::TupleIndex(name, _)
            | IrDataOp::OptionSome(name)
            | IrDataOp::NumericNegation(_, name)
            | IrDataOp::BoolNegation(name)
            | IrDataOp::ArrayLength(name)
            | IrDataOp::ArrayIsEmpty(name)
            | IrDataOp::ArrayEnumerate(name)
            | IrDataOp::IntToString(name)
            | IrDataOp::UrlFilter(name)
            | IrDataOp::StringEncodeUriComponent(name)
            | IrDataOp::StringLength(name)
            | IrDataOp::FloatToInt(name)
            | IrDataOp::IntToFloat(name) => f(*name),

            IrDataOp::Array(names) | IrDataOp::Tuple(names) | IrDataOp::StringConcat(names) => {
                for name in names {
                    f(*name);
                }
            }

            IrDataOp::Record(fields) | IrDataOp::Enum(_, fields) => {
                for (_, name) in fields {
                    f(*name);
                }
            }

            IrDataOp::NumericAdd(_, left, right)
            | IrDataOp::NumericSubtract(_, left, right)
            | IrDataOp::NumericMultiply(_, left, right)
            | IrDataOp::NumericDivide(_, left, right)
            | IrDataOp::IntRemainder(left, right)
            | IrDataOp::Equals(_, left, right)
            | IrDataOp::LessThan(_, left, right)
            | IrDataOp::LessThanOrEqual(_, left, right)
            | IrDataOp::ArrayFromRange(left, right)
            | IrDataOp::ArrayFromRangeInclusive(left, right)
            | IrDataOp::ArrayGet(left, right)
            | IrDataOp::ArrayConcat(left, right)
            | IrDataOp::StringContains(left, right)
            | IrDataOp::StringStartsWith(left, right)
            | IrDataOp::StringEndsWith(left, right) => {
                f(*left);
                f(*right);
            }

            IrDataOp::ArraySlice(array, start, end) | IrDataOp::StringSlice(array, start, end) => {
                f(*array);
                f(*start);
                f(*end);
            }
        }
    }

    pub fn for_each_operand_mut(&mut self, f: &mut impl FnMut(&mut ValueId)) {
        match self {
            IrDataOp::StringLiteral(_)
            | IrDataOp::IntLiteral(_)
            | IrDataOp::FloatLiteral(_)
            | IrDataOp::BoolLiteral(_)
            | IrDataOp::OptionNone => {}

            IrDataOp::FieldAccess(name, _)
            | IrDataOp::TupleIndex(name, _)
            | IrDataOp::OptionSome(name)
            | IrDataOp::NumericNegation(_, name)
            | IrDataOp::BoolNegation(name)
            | IrDataOp::ArrayLength(name)
            | IrDataOp::ArrayIsEmpty(name)
            | IrDataOp::ArrayEnumerate(name)
            | IrDataOp::IntToString(name)
            | IrDataOp::UrlFilter(name)
            | IrDataOp::StringEncodeUriComponent(name)
            | IrDataOp::StringLength(name)
            | IrDataOp::FloatToInt(name)
            | IrDataOp::IntToFloat(name) => f(name),

            IrDataOp::Array(names) | IrDataOp::Tuple(names) | IrDataOp::StringConcat(names) => {
                for name in names {
                    f(name);
                }
            }

            IrDataOp::Record(fields) | IrDataOp::Enum(_, fields) => {
                for (_, name) in fields {
                    f(name);
                }
            }

            IrDataOp::NumericAdd(_, left, right)
            | IrDataOp::NumericSubtract(_, left, right)
            | IrDataOp::NumericMultiply(_, left, right)
            | IrDataOp::NumericDivide(_, left, right)
            | IrDataOp::IntRemainder(left, right)
            | IrDataOp::Equals(_, left, right)
            | IrDataOp::LessThan(_, left, right)
            | IrDataOp::LessThanOrEqual(_, left, right)
            | IrDataOp::ArrayFromRange(left, right)
            | IrDataOp::ArrayFromRangeInclusive(left, right)
            | IrDataOp::ArrayGet(left, right)
            | IrDataOp::ArrayConcat(left, right)
            | IrDataOp::StringContains(left, right)
            | IrDataOp::StringStartsWith(left, right)
            | IrDataOp::StringEndsWith(left, right) => {
                f(left);
                f(right);
            }

            IrDataOp::ArraySlice(array, start, end) | IrDataOp::StringSlice(array, start, end) => {
                f(array);
                f(start);
                f(end);
            }
        }
    }
}

#[cfg(test)]
mod test_support {
    use super::IrDataOp;
    use crate::display::{join, write_tuple};
    use crate::hop::typing::{ComparableType, NumericType};
    use crate::ir::flat_type::FlatDataType;
    use std::fmt;

    impl fmt::Display for IrDataOp {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                IrDataOp::StringLiteral(value) => write!(f, "{:?}", value.as_str()),
                IrDataOp::IntLiteral(value) => write!(f, "{value}"),
                IrDataOp::FloatLiteral(value) => write!(f, "{value}"),
                IrDataOp::BoolLiteral(value) => write!(f, "{value}"),
                IrDataOp::FieldAccess(record, field) => write!(f, "{record}.{}", field.as_str()),
                IrDataOp::TupleIndex(tuple, index) => write!(f, "tuple_index({tuple}, {index})"),
                IrDataOp::Array(elements) => write!(f, "[{}]", join(elements, ", ")),
                IrDataOp::Tuple(elements) => write_tuple(f, elements),
                IrDataOp::Enum(variant_name, fields) if fields.is_empty() => {
                    f.write_str(variant_name.as_str())
                }
                IrDataOp::Record(fields) | IrDataOp::Enum(_, fields) => {
                    if let IrDataOp::Enum(variant_name, _) = self {
                        write!(f, "{} ", variant_name.as_str())?;
                    }
                    f.write_str("{")?;
                    for (i, (name, value)) in fields.iter().enumerate() {
                        let sep = if i > 0 { ", " } else { "" };
                        write!(f, "{sep}{}: {value}", name.as_str())?;
                    }
                    f.write_str("}")
                }
                IrDataOp::OptionSome(value) => write!(f, "Some({value})"),
                IrDataOp::OptionNone => f.write_str("None"),
                IrDataOp::StringConcat(parts) => write!(f, "string_concat({})", join(parts, ", ")),
                IrDataOp::StringContains(l, r) => write!(f, "string_contains({l}, {r})"),
                IrDataOp::StringStartsWith(l, r) => write!(f, "string_starts_with({l}, {r})"),
                IrDataOp::StringEndsWith(l, r) => write!(f, "string_ends_with({l}, {r})"),
                IrDataOp::StringEncodeUriComponent(operand) => {
                    write!(f, "encode_uri_component({operand})")
                }
                IrDataOp::StringLength(operand) => write!(f, "string_length({operand})"),
                IrDataOp::StringSlice(string, start, end) => {
                    write!(f, "string_slice({string}, {start}, {end})")
                }
                IrDataOp::NumericAdd(NumericType::Int, l, r) => write!(f, "int_add({l}, {r})"),
                IrDataOp::NumericAdd(NumericType::Float, l, r) => write!(f, "float_add({l}, {r})"),
                IrDataOp::NumericSubtract(NumericType::Int, l, r) => write!(f, "int_sub({l}, {r})"),
                IrDataOp::NumericSubtract(NumericType::Float, l, r) => {
                    write!(f, "float_sub({l}, {r})")
                }
                IrDataOp::NumericMultiply(NumericType::Int, l, r) => write!(f, "int_mul({l}, {r})"),
                IrDataOp::NumericMultiply(NumericType::Float, l, r) => {
                    write!(f, "float_mul({l}, {r})")
                }
                IrDataOp::NumericDivide(NumericType::Int, l, r) => write!(f, "int_div({l}, {r})"),
                IrDataOp::NumericDivide(NumericType::Float, l, r) => {
                    write!(f, "float_div({l}, {r})")
                }
                IrDataOp::IntRemainder(l, r) => write!(f, "int_rem({l}, {r})"),
                IrDataOp::Equals(FlatDataType::String, l, r) => write!(f, "string_eq({l}, {r})"),
                IrDataOp::Equals(FlatDataType::Bool, l, r) => write!(f, "bool_eq({l}, {r})"),
                IrDataOp::Equals(FlatDataType::Int, l, r) => write!(f, "int_eq({l}, {r})"),
                IrDataOp::Equals(typ, l, r) => write!(f, "eq[{typ}]({l}, {r})"),
                IrDataOp::LessThan(ComparableType::Int, l, r) => write!(f, "int_lt({l}, {r})"),
                IrDataOp::LessThan(ComparableType::Float, l, r) => write!(f, "float_lt({l}, {r})"),
                IrDataOp::LessThanOrEqual(ComparableType::Int, l, r) => {
                    write!(f, "int_lt_eq({l}, {r})")
                }
                IrDataOp::LessThanOrEqual(ComparableType::Float, l, r) => {
                    write!(f, "float_lt_eq({l}, {r})")
                }
                IrDataOp::ArrayFromRange(l, r) => write!(f, "array_from_range({l}, {r})"),
                IrDataOp::ArrayFromRangeInclusive(l, r) => {
                    write!(f, "array_from_range_inclusive({l}, {r})")
                }
                IrDataOp::NumericNegation(NumericType::Int, operand) => {
                    write!(f, "int_neg({operand})")
                }
                IrDataOp::NumericNegation(NumericType::Float, operand) => {
                    write!(f, "float_neg({operand})")
                }
                IrDataOp::BoolNegation(operand) => write!(f, "bool_not({operand})"),
                IrDataOp::ArrayLength(operand) => write!(f, "array_length({operand})"),
                IrDataOp::ArrayIsEmpty(operand) => write!(f, "array_is_empty({operand})"),
                IrDataOp::ArrayGet(array, index) => write!(f, "array_get({array}, {index})"),
                IrDataOp::ArrayConcat(l, r) => write!(f, "array_concat({l}, {r})"),
                IrDataOp::ArraySlice(array, start, end) => {
                    write!(f, "array_slice({array}, {start}, {end})")
                }
                IrDataOp::ArrayEnumerate(operand) => write!(f, "array_enumerate({operand})"),
                IrDataOp::IntToString(operand) => write!(f, "int_to_string({operand})"),
                IrDataOp::UrlFilter(operand) => write!(f, "url_filter({operand})"),
                IrDataOp::FloatToInt(operand) => write!(f, "float_to_int({operand})"),
                IrDataOp::IntToFloat(operand) => write!(f, "int_to_float({operand})"),
            }
        }
    }
}
