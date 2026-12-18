use crate::hop::typing::{ComparableType, NumericType};
use crate::ir::flat_type::FlatDataType;
use crate::ir::ir_binder::IrBinder;
use crate::ir::ir_binding::IrBinding;
use crate::ir::ir_data_op::IrDataOp;
use crate::ir::ir_function::IrFunction;
use crate::ir::ir_lambda::IrLambda;
use crate::ir::value_id::ValueId;
use crate::ir::writer_program::{
    WriterArrayFold, WriterArrayLoop, WriterBlock, WriterFor, WriterFunctionBody,
    WriterFunctionDeclaration, WriterOp, WriterPageDeclaration, WriterProgram, WriterStmt,
};
use crate::ir::writer_switch::WriterSwitch;
use crate::ir::writer_type::{WriterSignature, WriterType};
use crate::symbols::field_name::FieldName;
use crate::symbols::type_name::TypeName;
use pretty::Arena;

use super::Doc;

/// A backend for the Writer.
///
/// Operands are names, so a value never contains another value, and the
/// methods for values take the names they read. The type of a value is
/// the type of the let that holds it, and is passed along where the value
/// alone does not determine it.
pub trait Transpiler {
    fn transpile_program(&mut self, program: &WriterProgram) -> String;
    /// The type of a name in scope, as the parameter, binder or let that
    /// binds it declares it. Used to pick the form of an op by the types
    /// of its operands.
    fn name_type(&self, name: ValueId) -> &WriterType;
    fn transpile_page<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: &'a TypeName,
        page: &'a WriterPageDeclaration,
    ) -> Doc<'a>;
    fn transpile_function_def<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        function: &'a WriterFunctionDeclaration,
    ) -> Doc<'a>;

    // Statements
    fn transpile_write_statement<'a>(&mut self, arena: &'a Arena<'a>, content: &'a str) -> Doc<'a>;
    fn transpile_write_string_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: ValueId,
    ) -> Doc<'a>;
    fn transpile_write_encoded_string_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: ValueId,
    ) -> Doc<'a>;
    fn transpile_write_encoded_float_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        name: ValueId,
    ) -> Doc<'a>;
    fn transpile_write_function_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        function: &'a IrFunction,
        args: &'a [ValueId],
    ) -> Doc<'a>;
    fn transpile_for_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        var: Option<&'a IrBinder<WriterType>>,
        array: ValueId,
        body: &'a [WriterStmt],
    ) -> Doc<'a>;
    fn transpile_let_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        let_: &'a IrBinding<WriterType, WriterOp>,
    ) -> Doc<'a>;
    fn transpile_match_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        match_: &'a WriterSwitch<Vec<WriterStmt>>,
    ) -> Doc<'a>;
    fn transpile_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        statement: &'a WriterStmt,
    ) -> Doc<'a> {
        match statement {
            WriterStmt::Let(let_) => self.transpile_let_statement(arena, let_),
            WriterStmt::Write(content) => self.transpile_write_statement(arena, content),
            WriterStmt::WriteString(name) => self.transpile_write_string_statement(arena, *name),
            WriterStmt::WriteEncodedString(name) => {
                self.transpile_write_encoded_string_statement(arena, *name)
            }
            WriterStmt::WriteEncodedFloat(name) => {
                self.transpile_write_encoded_float_statement(arena, *name)
            }
            WriterStmt::WriteFunction(function, args) => {
                self.transpile_write_function_statement(arena, function, args)
            }
            WriterStmt::HtmlFor(WriterFor { var, array, body }) => {
                self.transpile_for_statement(arena, var.as_ref(), *array, body)
            }
            WriterStmt::Match(match_) => self.transpile_match_statement(arena, match_),
            WriterStmt::WriteApply(closure, args) => {
                self.transpile_write_apply_statement(arena, *closure, args)
            }
        }
    }
    fn transpile_statements<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        statements: &'a [WriterStmt],
    ) -> Doc<'a>;
    /// The lets of a value block followed by whatever delivers the result:
    /// a return in a function body or a match arm, or the result itself
    /// where a block is an expression.
    fn transpile_value_block<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        block: &'a WriterBlock,
    ) -> Doc<'a>;

    // Types
    fn transpile_bool_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a>;
    fn transpile_string_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a>;
    fn transpile_float_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a>;
    fn transpile_int_type<'a>(&mut self, arena: &'a Arena<'a>) -> Doc<'a>;
    fn transpile_array_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        element_type: &WriterType,
    ) -> Doc<'a>;
    fn transpile_option_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        inner_type: &WriterType,
    ) -> Doc<'a>;
    fn transpile_tuple_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        element_types: &[WriterType],
    ) -> Doc<'a>;
    fn transpile_record_type<'a>(&mut self, arena: &'a Arena<'a>, name: &str) -> Doc<'a>;
    fn transpile_enum_type<'a>(&mut self, arena: &'a Arena<'a>, name: &str) -> Doc<'a>;
    fn transpile_closure_type<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        signature: &WriterSignature,
    ) -> Doc<'a>;

    // Closures. `typ` is the type of the let that binds the lambda.
    fn transpile_lambda<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        lambda: &'a IrLambda<WriterType, WriterFunctionBody>,
        typ: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_apply<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        closure: ValueId,
        args: &'a [ValueId],
    ) -> Doc<'a>;
    fn transpile_write_apply_statement<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        closure: ValueId,
        args: &'a [ValueId],
    ) -> Doc<'a>;
    fn transpile_type<'a>(&mut self, arena: &'a Arena<'a>, t: &WriterType) -> Doc<'a> {
        match t {
            WriterType::Bool => self.transpile_bool_type(arena),
            WriterType::String => self.transpile_string_type(arena),
            WriterType::Float => self.transpile_float_type(arena),
            WriterType::Int => self.transpile_int_type(arena),
            WriterType::Array(elem) => self.transpile_array_type(arena, elem),
            WriterType::Option(inner) => self.transpile_option_type(arena, inner),
            WriterType::Tuple(elements) => self.transpile_tuple_type(arena, elements),
            WriterType::Record(name) => self.transpile_record_type(arena, name.as_str()),
            WriterType::Enum(name) => self.transpile_enum_type(arena, name.as_str()),
            WriterType::Function(signature) => self.transpile_closure_type(arena, signature),
        }
    }

    // Values
    fn transpile_field_access<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        record: ValueId,
        field: &'a FieldName,
    ) -> Doc<'a>;
    fn transpile_string_literal<'a>(&mut self, arena: &'a Arena<'a>, value: &'a str) -> Doc<'a>;
    fn transpile_bool_literal<'a>(&mut self, arena: &'a Arena<'a>, value: bool) -> Doc<'a>;
    fn transpile_float_literal<'a>(&mut self, arena: &'a Arena<'a>, value: f64) -> Doc<'a>;
    fn transpile_int_literal<'a>(&mut self, arena: &'a Arena<'a>, value: i32) -> Doc<'a>;
    fn transpile_array_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        elements: &'a [ValueId],
        elem_type: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_array_from_range<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a>;
    /// The array of the Ints from start to end inclusive.
    fn transpile_array_from_range_inclusive<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a>;
    fn transpile_tuple_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        elements: &'a [ValueId],
        element_types: &'a [WriterType],
    ) -> Doc<'a>;
    fn transpile_tuple_index<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        tuple: ValueId,
        index: usize,
    ) -> Doc<'a>;
    fn transpile_string_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_bool_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_data_equals<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_less_than<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_less_than<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_less_than_or_equal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_less_than_or_equal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_not<'a>(&mut self, arena: &'a Arena<'a>, operand: ValueId) -> Doc<'a>;
    fn transpile_int_negation<'a>(&mut self, arena: &'a Arena<'a>, operand: ValueId) -> Doc<'a>;
    fn transpile_float_negation<'a>(&mut self, arena: &'a Arena<'a>, operand: ValueId) -> Doc<'a>;
    fn transpile_string_concat<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        parts: &'a [ValueId],
    ) -> Doc<'a>;
    fn transpile_int_add<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_add<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_subtract<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_subtract<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_multiply<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_multiply<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_divide<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_divide<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_int_remainder<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_record_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        record_name: &'a str,
        fields: &'a [(FieldName, ValueId)],
    ) -> Doc<'a>;
    fn transpile_enum_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        enum_name: &'a str,
        variant_name: &'a str,
        fields: &'a [(FieldName, ValueId)],
    ) -> Doc<'a>;
    fn transpile_option_literal<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        value: Option<ValueId>,
        inner_type: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_match_value<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        match_: &'a WriterSwitch<WriterBlock>,
    ) -> Doc<'a>;
    fn transpile_function_call_value<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        function: &'a IrFunction,
        args: &'a [ValueId],
    ) -> Doc<'a>;
    fn transpile_array_length<'a>(&mut self, arena: &'a Arena<'a>, array: ValueId) -> Doc<'a>;
    fn transpile_string_contains<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        other: ValueId,
    ) -> Doc<'a>;
    fn transpile_string_starts_with<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        other: ValueId,
    ) -> Doc<'a>;
    fn transpile_string_ends_with<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        other: ValueId,
    ) -> Doc<'a>;
    fn transpile_string_length<'a>(&mut self, arena: &'a Arena<'a>, string: ValueId) -> Doc<'a>;
    fn transpile_string_slice<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        string: ValueId,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a>;
    fn transpile_array_is_empty<'a>(&mut self, arena: &'a Arena<'a>, array: ValueId) -> Doc<'a>;
    fn transpile_array_get<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        array: ValueId,
        index: ValueId,
        element_type: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_array_concat<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        left: ValueId,
        right: ValueId,
    ) -> Doc<'a>;
    fn transpile_array_slice<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        array: ValueId,
        start: ValueId,
        end: ValueId,
    ) -> Doc<'a>;
    fn transpile_array_enumerate<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        array: ValueId,
        element_type: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_array_loop<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        loop_: &'a WriterArrayLoop,
        typ: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_array_fold<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        fold: &'a WriterArrayFold,
        typ: &'a WriterType,
    ) -> Doc<'a>;
    fn transpile_int_to_string<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a>;
    fn transpile_url_filter<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a>;
    fn transpile_encode_uri_component<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        value: ValueId,
    ) -> Doc<'a>;
    fn transpile_float_to_int<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a>;
    fn transpile_int_to_float<'a>(&mut self, arena: &'a Arena<'a>, value: ValueId) -> Doc<'a>;
    /// The expression for an op, given the type of the let that holds it.
    fn transpile_op<'a>(
        &mut self,
        arena: &'a Arena<'a>,
        op: &'a WriterOp,
        typ: &'a WriterType,
    ) -> Doc<'a> {
        match op {
            WriterOp::Data(IrDataOp::StringLiteral(value)) => {
                self.transpile_string_literal(arena, value.as_str())
            }
            WriterOp::Data(IrDataOp::IntLiteral(value)) => {
                self.transpile_int_literal(arena, *value)
            }
            WriterOp::Data(IrDataOp::FloatLiteral(value)) => {
                self.transpile_float_literal(arena, *value)
            }
            WriterOp::Data(IrDataOp::BoolLiteral(value)) => {
                self.transpile_bool_literal(arena, *value)
            }
            WriterOp::Data(IrDataOp::FieldAccess(record, field)) => {
                self.transpile_field_access(arena, *record, field)
            }
            WriterOp::Data(IrDataOp::TupleIndex(tuple, index)) => {
                self.transpile_tuple_index(arena, *tuple, *index)
            }
            WriterOp::Data(IrDataOp::Array(elements)) => match typ {
                WriterType::Array(elem_type) => {
                    self.transpile_array_literal(arena, elements, elem_type)
                }
                _ => unreachable!("Array value must have Array type"),
            },
            WriterOp::Data(IrDataOp::Tuple(elements)) => match typ {
                WriterType::Tuple(element_types) => {
                    self.transpile_tuple_literal(arena, elements, element_types)
                }
                _ => unreachable!("Tuple value must have Tuple type"),
            },
            WriterOp::Data(IrDataOp::Record(fields)) => match typ {
                WriterType::Record(name) => {
                    self.transpile_record_literal(arena, name.as_str(), fields)
                }
                _ => unreachable!("Record value must have a Record type"),
            },
            WriterOp::Data(IrDataOp::Enum(variant_name, fields)) => match typ {
                WriterType::Enum(name) => {
                    self.transpile_enum_literal(arena, name.as_str(), variant_name.as_str(), fields)
                }
                _ => unreachable!("Enum value must have an Enum type"),
            },
            WriterOp::Data(IrDataOp::OptionSome(value)) => match typ {
                WriterType::Option(inner_type) => {
                    self.transpile_option_literal(arena, Some(*value), inner_type)
                }
                _ => unreachable!("Option value must have Option type"),
            },
            WriterOp::Data(IrDataOp::OptionNone) => match typ {
                WriterType::Option(inner_type) => {
                    self.transpile_option_literal(arena, None, inner_type)
                }
                _ => unreachable!("Option value must have Option type"),
            },
            WriterOp::Data(IrDataOp::StringConcat(parts)) => {
                self.transpile_string_concat(arena, parts)
            }
            WriterOp::Data(IrDataOp::NumericAdd(typ, left, right)) => match typ {
                NumericType::Int => self.transpile_int_add(arena, *left, *right),
                NumericType::Float => self.transpile_float_add(arena, *left, *right),
            },
            WriterOp::Data(IrDataOp::NumericSubtract(typ, left, right)) => match typ {
                NumericType::Int => self.transpile_int_subtract(arena, *left, *right),
                NumericType::Float => self.transpile_float_subtract(arena, *left, *right),
            },
            WriterOp::Data(IrDataOp::NumericMultiply(typ, left, right)) => match typ {
                NumericType::Int => self.transpile_int_multiply(arena, *left, *right),
                NumericType::Float => self.transpile_float_multiply(arena, *left, *right),
            },
            WriterOp::Data(IrDataOp::NumericDivide(typ, left, right)) => match typ {
                NumericType::Int => self.transpile_int_divide(arena, *left, *right),
                NumericType::Float => self.transpile_float_divide(arena, *left, *right),
            },
            WriterOp::Data(IrDataOp::IntRemainder(left, right)) => {
                self.transpile_int_remainder(arena, *left, *right)
            }
            WriterOp::Data(IrDataOp::Equals(typ, left, right)) => match typ {
                FlatDataType::String => self.transpile_string_equals(arena, *left, *right),
                FlatDataType::Bool => self.transpile_bool_equals(arena, *left, *right),
                FlatDataType::Int => self.transpile_int_equals(arena, *left, *right),
                _ => self.transpile_data_equals(arena, *left, *right),
            },
            WriterOp::Data(IrDataOp::LessThan(typ, left, right)) => match typ {
                ComparableType::Int => self.transpile_int_less_than(arena, *left, *right),
                ComparableType::Float => self.transpile_float_less_than(arena, *left, *right),
            },
            WriterOp::Data(IrDataOp::LessThanOrEqual(typ, left, right)) => match typ {
                ComparableType::Int => self.transpile_int_less_than_or_equal(arena, *left, *right),
                ComparableType::Float => {
                    self.transpile_float_less_than_or_equal(arena, *left, *right)
                }
            },
            WriterOp::Data(IrDataOp::ArrayFromRange(left, right)) => {
                self.transpile_array_from_range(arena, *left, *right)
            }
            WriterOp::Data(IrDataOp::ArrayFromRangeInclusive(left, right)) => {
                self.transpile_array_from_range_inclusive(arena, *left, *right)
            }
            WriterOp::Data(IrDataOp::NumericNegation(typ, operand)) => match typ {
                NumericType::Int => self.transpile_int_negation(arena, *operand),
                NumericType::Float => self.transpile_float_negation(arena, *operand),
            },
            WriterOp::Data(IrDataOp::BoolNegation(operand)) => self.transpile_not(arena, *operand),
            WriterOp::Data(IrDataOp::ArrayLength(operand)) => {
                self.transpile_array_length(arena, *operand)
            }
            WriterOp::Data(IrDataOp::StringContains(string, other)) => {
                self.transpile_string_contains(arena, *string, *other)
            }
            WriterOp::Data(IrDataOp::StringStartsWith(string, other)) => {
                self.transpile_string_starts_with(arena, *string, *other)
            }
            WriterOp::Data(IrDataOp::StringEndsWith(string, other)) => {
                self.transpile_string_ends_with(arena, *string, *other)
            }
            WriterOp::Data(IrDataOp::StringLength(operand)) => {
                self.transpile_string_length(arena, *operand)
            }
            WriterOp::Data(IrDataOp::StringSlice(string, start, end)) => {
                self.transpile_string_slice(arena, *string, *start, *end)
            }
            WriterOp::Data(IrDataOp::ArrayIsEmpty(operand)) => {
                self.transpile_array_is_empty(arena, *operand)
            }
            WriterOp::Data(IrDataOp::ArrayGet(array, index)) => match typ {
                WriterType::Option(element_type) => {
                    self.transpile_array_get(arena, *array, *index, element_type)
                }
                _ => unreachable!("ArrayGet must produce an Option"),
            },
            WriterOp::Data(IrDataOp::ArrayConcat(left, right)) => {
                self.transpile_array_concat(arena, *left, *right)
            }
            WriterOp::Data(IrDataOp::ArraySlice(array, start, end)) => {
                self.transpile_array_slice(arena, *array, *start, *end)
            }
            WriterOp::Data(IrDataOp::ArrayEnumerate(array)) => match typ {
                WriterType::Array(pair) => match pair.as_ref() {
                    WriterType::Tuple(types) if types.len() == 2 => {
                        self.transpile_array_enumerate(arena, *array, &types[1])
                    }
                    _ => unreachable!("ArrayEnumerate must produce an Array of pairs"),
                },
                _ => unreachable!("ArrayEnumerate must produce an Array"),
            },
            WriterOp::Data(IrDataOp::IntToString(operand)) => {
                self.transpile_int_to_string(arena, *operand)
            }
            WriterOp::Data(IrDataOp::UrlFilter(operand)) => {
                self.transpile_url_filter(arena, *operand)
            }
            WriterOp::Data(IrDataOp::StringEncodeUriComponent(operand)) => {
                self.transpile_encode_uri_component(arena, *operand)
            }
            WriterOp::Data(IrDataOp::FloatToInt(operand)) => {
                self.transpile_float_to_int(arena, *operand)
            }
            WriterOp::Data(IrDataOp::IntToFloat(operand)) => {
                self.transpile_int_to_float(arena, *operand)
            }
            WriterOp::Call(function, args) => {
                self.transpile_function_call_value(arena, function, args)
            }
            WriterOp::Match(match_) => self.transpile_match_value(arena, match_),
            WriterOp::ArrayLoop(loop_) => self.transpile_array_loop(arena, loop_, typ),
            WriterOp::ArrayFold(fold) => self.transpile_array_fold(arena, fold, typ),
            WriterOp::Lambda(lambda) => self.transpile_lambda(arena, lambda, typ),
            WriterOp::Apply(closure, args) => self.transpile_apply(arena, *closure, args),
        }
    }
}
