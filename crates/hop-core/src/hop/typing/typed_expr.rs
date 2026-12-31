use std::fmt::{self, Display, Write};

use crate::display::{Indent, join, write_lines, write_tuple};
use crate::document::{CheapString, DocumentRange};
use crate::document_id::DocumentId;
use crate::hop::typing::typed_pattern::TypedPattern;
use crate::html::HtmlElementKind;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;
use crate::symbols::var_name::VarName;
use rooted_paths::RootRelativeFilePath;

use super::r#type::{ComparableType, DataType, NumericType, Type, TypeHead};

#[derive(Debug, Clone)]
pub enum TypedExpr {
    Var {
        value: VarName,
        typ: Type,
    },

    /// A parameter that the rest of the enclosing function adds, passed on
    /// to a callee at a `...rest` spread. Unlike a `Var`, it reads the
    /// parameter even where the body binds the same name.
    ForwardedParam {
        value: VarName,
        typ: Type,
    },

    FieldAccess {
        record: Box<Self>,
        field: FieldName,
        typ: Type,
    },

    StringLiteral {
        value: CheapString,
    },

    BoolLiteral {
        value: bool,
    },

    FloatLiteral {
        value: f64,
    },

    IntLiteral {
        value: i32,
    },

    Array {
        elements: Vec<Self>,
        typ: Type,
    },

    Tuple {
        elements: Vec<Self>,
        typ: Type,
    },

    Record {
        type_name: TypeName,
        fields: Vec<(FieldName, Self)>,
        typ: Type,
    },

    RecordUpdate {
        type_name: TypeName,
        base: Box<Self>,
        fields: Vec<(FieldName, TypedRecordUpdateField)>,
        typ: Type,
    },

    Enum {
        type_name: TypeName,
        variant_name: TypeName,
        fields: Vec<(FieldName, Self)>,
        typ: Type,
    },

    Option {
        value: Option<Box<Self>>,
        typ: Type,
    },

    Match {
        subject: Box<Self>,
        arms: Vec<(TypedPattern, Self)>,
        typ: Type,
    },

    StringConcat {
        parts: Vec<Self>,
    },

    Join {
        args: Vec<Self>,
    },

    Format {
        template: CheapString,
        args: Vec<Self>,
    },

    NumericAdd {
        left: Box<Self>,
        right: Box<Self>,
        operand_types: NumericType,
    },

    NumericSubtract {
        left: Box<Self>,
        right: Box<Self>,
        operand_types: NumericType,
    },

    NumericMultiply {
        left: Box<Self>,
        right: Box<Self>,
        operand_types: NumericType,
    },

    NumericDivide {
        left: Box<Self>,
        right: Box<Self>,
        operand_types: NumericType,
    },

    BoolNegation {
        operand: Box<Self>,
    },

    NumericNegation {
        operand: Box<Self>,
        operand_type: NumericType,
    },

    BoolLogicalAnd {
        left: Box<Self>,
        right: Box<Self>,
    },

    BoolLogicalOr {
        left: Box<Self>,
        right: Box<Self>,
    },

    Equals {
        left: Box<Self>,
        right: Box<Self>,
        operand_type: DataType,
    },

    NotEquals {
        left: Box<Self>,
        right: Box<Self>,
        operand_type: DataType,
    },

    LessThan {
        left: Box<Self>,
        right: Box<Self>,
        operand_type: ComparableType,
    },

    GreaterThan {
        left: Box<Self>,
        right: Box<Self>,
        operand_type: ComparableType,
    },

    LessThanOrEqual {
        left: Box<Self>,
        right: Box<Self>,
        operand_type: ComparableType,
    },

    GreaterThanOrEqual {
        left: Box<Self>,
        right: Box<Self>,
        operand_type: ComparableType,
    },

    Block {
        statements: Vec<TypedStatement>,
        tail: Box<Self>,
    },

    For {
        pattern: TypedPattern,
        array: Box<Self>,
        key: Option<Box<Self>>,
        body: Box<Self>,
        typ: Type,
    },

    StringContains {
        string: Box<Self>,
        other: Box<Self>,
    },

    StringStartsWith {
        string: Box<Self>,
        other: Box<Self>,
    },

    StringEndsWith {
        string: Box<Self>,
        other: Box<Self>,
    },

    StringEncodeUriComponent {
        string: Box<Self>,
    },

    StringLength {
        string: Box<Self>,
    },

    StringSlice {
        string: Box<Self>,
        start: Box<Self>,
        end: Box<Self>,
    },

    ArrayLength {
        array: Box<Self>,
    },

    ArrayIsEmpty {
        array: Box<Self>,
    },

    ArrayGet {
        array: Box<Self>,
        index: Box<Self>,
        typ: Type,
    },

    ArraySlice {
        array: Box<Self>,
        start: Box<Self>,
        end: Box<Self>,
    },

    ArrayEnumerate {
        array: Box<Self>,
        typ: Type,
    },

    Range {
        start: Box<Self>,
        end: Box<Self>,
    },

    RangeInclusive {
        start: Box<Self>,
        end: Box<Self>,
    },

    ArrayFilter {
        array: Box<Self>,
        f: Box<Self>,
    },

    ArrayMap {
        array: Box<Self>,
        f: Box<Self>,
        typ: Type,
    },

    ArrayFold {
        array: Box<Self>,
        init: Box<Self>,
        f: Box<Self>,
        typ: Type,
    },

    ArrayAll {
        array: Box<Self>,
        f: Box<Self>,
    },

    ArrayAny {
        array: Box<Self>,
        f: Box<Self>,
    },

    ArrayFind {
        array: Box<Self>,
        f: Box<Self>,
        typ: Type,
    },

    ArrayConcat {
        left: Box<Self>,
        right: Box<Self>,
    },

    OptionMap {
        option: Box<Self>,
        f: Box<Self>,
        typ: Type,
    },

    OptionAndThen {
        option: Box<Self>,
        f: Box<Self>,
        typ: Type,
    },

    IntRemainder {
        left: Box<Self>,
        right: Box<Self>,
    },

    IntToString {
        value: Box<Self>,
    },

    IntToFloat {
        value: Box<Self>,
    },

    FloatToInt {
        value: Box<Self>,
    },

    HtmlConcat {
        parts: Vec<Self>,
    },

    HtmlText {
        value: CheapString,
    },

    HtmlEscape {
        expr: Box<Self>,
    },

    Element {
        element: HtmlElementKind,
        attrs: TypedAttrs,
        children: Box<Self>,
    },

    Asset {
        path: RootRelativeFilePath,
    },

    State {
        initial: Box<Self>,
        typ: Type,
    },

    Interval {
        period: Box<Self>,
        handler: Box<Self>,
    },

    KeydownListener {
        handler: Box<Self>,
    },

    Assert {
        condition: Box<Self>,
        range: DocumentRange,
    },

    AssertEq {
        left: Box<Self>,
        right: Box<Self>,
        range: DocumentRange,
    },

    Lambda {
        params: Vec<(TypedPattern, Type)>,
        body: Box<Self>,
        typ: Type,
    },

    Apply {
        callee: VarName,
        args: Vec<Self>,
        typ: Type,
    },

    Call {
        owner: Option<TypeHead>,
        function_name: FunctionName,
        module: DocumentId,
        type_args: Vec<(TypeName, DataType)>,
        args: Vec<(VarName, Self)>,
        rest: Option<(VarName, Box<TypedAttrs>)>,
        is_island_boundary: bool,
        typ: Type,
    },
}

#[derive(Debug, Clone)]
pub enum TypedRecordUpdateField {
    /// A field supplied in the record expression.
    Explicit(TypedExpr),
    /// A field read from the base record, which has the given type.
    FromBase(Type),
}

/// The value of an attribute written on an element, or received by a rest
/// parameter.
#[derive(Debug, Clone)]
pub enum TypedAttribute {
    /// An attribute with a value, as in `id={e}`. The value is a `String`,
    /// escaped when rendered.
    Value(TypedExpr),
    /// A boolean attribute, as in `disabled={e}`. The element has the
    /// attribute, without a value, when the condition is true, and does not
    /// have it otherwise. The condition is a `Bool`.
    Presence(TypedExpr),
    /// The handler of a click, as in `on:click={e}`. The handler is a
    /// `MutFn[Tuple[]]`.
    Handler(TypedExpr),
}

/// The attributes an element or a rest parameter receives: those written at
/// the site, by name in the order they are written, followed by those
/// forwarded through a `...rest` spread.
#[derive(Debug, Clone)]
pub struct TypedLetBinding {
    pub pattern: TypedPattern,
    pub value: TypedExpr,
}

#[derive(Debug, Clone)]
pub enum TypedStatement {
    Let(TypedLetBinding),
    Expr(TypedExpr),
}

#[derive(Debug, Clone)]
pub struct TypedAttrs {
    pub attributes: Vec<(AttributeName, TypedAttribute)>,
    pub spread: Option<VarName>,
}

impl TypedExpr {
    pub fn typ(&self) -> Type {
        match self {
            TypedExpr::Var { typ, .. }
            | TypedExpr::ForwardedParam { typ, .. }
            | TypedExpr::FieldAccess { typ, .. }
            | TypedExpr::Array { typ, .. }
            | TypedExpr::Tuple { typ, .. }
            | TypedExpr::Record { typ, .. }
            | TypedExpr::RecordUpdate { typ, .. }
            | TypedExpr::Enum { typ, .. }
            | TypedExpr::Option { typ, .. }
            | TypedExpr::Match { typ, .. }
            | TypedExpr::For { typ, .. }
            | TypedExpr::OptionMap { typ, .. }
            | TypedExpr::OptionAndThen { typ, .. }
            | TypedExpr::ArrayGet { typ, .. }
            | TypedExpr::ArrayEnumerate { typ, .. }
            | TypedExpr::ArrayMap { typ, .. }
            | TypedExpr::ArrayFold { typ, .. }
            | TypedExpr::ArrayFind { typ, .. }
            | TypedExpr::State { typ, .. }
            | TypedExpr::Lambda { typ, .. }
            | TypedExpr::Apply { typ, .. }
            | TypedExpr::Call { typ, .. } => typ.clone(),

            TypedExpr::Block { tail, .. } => tail.typ(),

            TypedExpr::ArrayConcat { left, .. } => left.typ(),

            TypedExpr::ArraySlice { array, .. } => array.typ(),

            TypedExpr::ArrayFilter { array, .. } => array.typ(),

            TypedExpr::Range { .. } | TypedExpr::RangeInclusive { .. } => {
                Type::array(DataType::Int)
            }

            TypedExpr::Assert { .. }
            | TypedExpr::AssertEq { .. }
            | TypedExpr::Interval { .. }
            | TypedExpr::KeydownListener { .. } => Type::UNIT,

            TypedExpr::FloatLiteral { .. } | TypedExpr::IntToFloat { .. } => Type::FLOAT,
            TypedExpr::IntLiteral { .. } | TypedExpr::IntRemainder { .. } => Type::INT,

            TypedExpr::StringConcat { .. }
            | TypedExpr::StringLiteral { .. }
            | TypedExpr::IntToString { .. }
            | TypedExpr::StringEncodeUriComponent { .. }
            | TypedExpr::StringSlice { .. }
            | TypedExpr::Asset { .. }
            | TypedExpr::Join { .. }
            | TypedExpr::Format { .. } => Type::STRING,

            TypedExpr::NumericAdd { operand_types, .. }
            | TypedExpr::NumericSubtract { operand_types, .. }
            | TypedExpr::NumericMultiply { operand_types, .. }
            | TypedExpr::NumericDivide { operand_types, .. }
            | TypedExpr::NumericNegation {
                operand_type: operand_types,
                ..
            } => match operand_types {
                NumericType::Int => Type::INT,
                NumericType::Float => Type::FLOAT,
            },

            TypedExpr::BoolLiteral { .. }
            | TypedExpr::BoolNegation { .. }
            | TypedExpr::Equals { .. }
            | TypedExpr::NotEquals { .. }
            | TypedExpr::LessThan { .. }
            | TypedExpr::GreaterThan { .. }
            | TypedExpr::LessThanOrEqual { .. }
            | TypedExpr::GreaterThanOrEqual { .. }
            | TypedExpr::BoolLogicalAnd { .. }
            | TypedExpr::BoolLogicalOr { .. }
            | TypedExpr::StringContains { .. }
            | TypedExpr::StringStartsWith { .. }
            | TypedExpr::StringEndsWith { .. }
            | TypedExpr::ArrayIsEmpty { .. }
            | TypedExpr::ArrayAll { .. }
            | TypedExpr::ArrayAny { .. } => Type::BOOL,

            TypedExpr::ArrayLength { .. }
            | TypedExpr::StringLength { .. }
            | TypedExpr::FloatToInt { .. } => Type::INT,

            TypedExpr::HtmlConcat { .. }
            | TypedExpr::HtmlText { .. }
            | TypedExpr::HtmlEscape { .. }
            | TypedExpr::Element { .. } => Type::HTML,
        }
    }
}

impl Display for TypedAttrs {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.attributes.is_empty() && self.spread.is_none() {
            return f.write_str("[]");
        }
        f.write_str("[")?;
        {
            let mut lines = Indent::new(f);
            for (name, attribute) in &self.attributes {
                let name = name.as_str();
                match attribute {
                    TypedAttribute::Value(value) => write!(lines, "\n{name}: escape({value}),")?,
                    TypedAttribute::Presence(value) | TypedAttribute::Handler(value) => {
                        write!(lines, "\n{name}: {value},")?;
                    }
                }
            }
            if let Some(spread) = &self.spread {
                write!(lines, "\n...{},", spread.as_str())?;
            }
        }
        f.write_str("\n]")
    }
}

impl Display for TypedExpr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TypedExpr::Var { value, .. } | TypedExpr::ForwardedParam { value, .. } => {
                f.write_str(value.as_str())
            }
            TypedExpr::FieldAccess { record, field, .. } => {
                write!(f, "{record}.{}", field.as_str())
            }
            TypedExpr::StringLiteral { value, .. } => write!(f, "{:?}", value.as_str()),
            TypedExpr::BoolLiteral { value, .. } => write!(f, "{value}"),
            TypedExpr::FloatLiteral { value, .. } => write!(f, "{value}"),
            TypedExpr::IntLiteral { value, .. } => write!(f, "{value}"),
            TypedExpr::Array { elements, .. } => write!(f, "[{}]", join(elements, ", ")),
            TypedExpr::Tuple { elements, .. } => write_tuple(f, elements),
            TypedExpr::Record {
                type_name, fields, ..
            } => {
                write!(f, "{} {{", type_name.as_str())?;
                for (i, (name, value)) in fields.iter().enumerate() {
                    let sep = if i > 0 { ", " } else { "" };
                    write!(f, "{sep}{}: {value}", name.as_str())?;
                }
                f.write_str("}")
            }
            TypedExpr::RecordUpdate {
                type_name,
                base,
                fields,
                ..
            } => {
                write!(f, "{} {{...{base}", type_name.as_str())?;
                for (name, field) in fields {
                    if let TypedRecordUpdateField::Explicit(value) = field {
                        write!(f, ", {}: {value}", name.as_str())?;
                    }
                }
                f.write_str("}")
            }
            TypedExpr::StringConcat { parts } => {
                write!(f, "string_concat({})", join(parts, ", "))
            }
            TypedExpr::Join { args } => write!(f, "join!({})", join(args, ", ")),
            TypedExpr::Format { template, args } => {
                write!(f, "format!({:?}", template.as_str())?;
                for arg in args {
                    write!(f, ", {arg}")?;
                }
                f.write_str(")")
            }
            TypedExpr::NumericAdd { left, right, .. } => write!(f, "add({left}, {right})"),
            TypedExpr::NumericSubtract { left, right, .. } => write!(f, "sub({left}, {right})"),
            TypedExpr::NumericMultiply { left, right, .. } => write!(f, "mul({left}, {right})"),
            TypedExpr::NumericDivide { left, right, .. } => write!(f, "div({left}, {right})"),
            TypedExpr::IntRemainder { left, right } => write!(f, "rem({left}, {right})"),
            TypedExpr::BoolNegation { operand, .. } => write!(f, "not({operand})"),
            TypedExpr::NumericNegation { operand, .. } => write!(f, "neg({operand})"),
            TypedExpr::Equals { left, right, .. } => write!(f, "eq({left}, {right})"),
            TypedExpr::NotEquals { left, right, .. } => write!(f, "not_eq({left}, {right})"),
            TypedExpr::LessThan { left, right, .. } => write!(f, "lt({left}, {right})"),
            TypedExpr::GreaterThan { left, right, .. } => write!(f, "gt({left}, {right})"),
            TypedExpr::LessThanOrEqual { left, right, .. } => write!(f, "lt_eq({left}, {right})"),
            TypedExpr::GreaterThanOrEqual { left, right, .. } => {
                write!(f, "gt_eq({left}, {right})")
            }
            TypedExpr::BoolLogicalAnd { left, right, .. } => write!(f, "and({left}, {right})"),
            TypedExpr::BoolLogicalOr { left, right, .. } => write!(f, "or({left}, {right})"),
            TypedExpr::Enum {
                type_name,
                variant_name,
                fields,
                ..
            } => {
                write!(f, "{}::{}", type_name.as_str(), variant_name.as_str())?;
                if !fields.is_empty() {
                    f.write_str(" {")?;
                    for (i, (name, value)) in fields.iter().enumerate() {
                        let sep = if i > 0 { ", " } else { "" };
                        write!(f, "{sep}{}: {value}", name.as_str())?;
                    }
                    f.write_str("}")?;
                }
                Ok(())
            }
            TypedExpr::Option { value, .. } => match value {
                Some(inner) => write!(f, "Some({inner})"),
                None => f.write_str("None"),
            },
            TypedExpr::Match { subject, arms, .. } => {
                write!(f, "match {subject} {{")?;
                {
                    let mut lines = Indent::new(f);
                    for (pattern, body) in arms {
                        write!(lines, "\n{pattern} => {body},")?;
                    }
                }
                f.write_str(if arms.is_empty() { "}" } else { "\n}" })
            }
            TypedExpr::Block { statements, tail } => {
                for statement in statements {
                    match statement {
                        TypedStatement::Let(binding) => {
                            write!(f, "let {} = {} in ", binding.pattern, binding.value)?;
                        }
                        TypedStatement::Expr(expr) => write!(f, "{expr}; ")?,
                    }
                }
                write!(f, "{tail}")
            }
            TypedExpr::ArrayLength { array } => write!(f, "{array}.len()"),
            TypedExpr::StringContains { string, other } => {
                write!(f, "{string}.contains({other})")
            }
            TypedExpr::StringStartsWith { string, other } => {
                write!(f, "{string}.starts_with({other})")
            }
            TypedExpr::StringEndsWith { string, other } => {
                write!(f, "{string}.ends_with({other})")
            }
            TypedExpr::StringEncodeUriComponent { string } => {
                write!(f, "{string}.encode_uri_component()")
            }
            TypedExpr::StringLength { string } => write!(f, "{string}.len()"),
            TypedExpr::StringSlice { string, start, end } => {
                write!(f, "{string}.slice({start}, {end})")
            }
            TypedExpr::ArrayIsEmpty { array } => write!(f, "{array}.is_empty()"),
            TypedExpr::ArrayGet { array, index, .. } => write!(f, "{array}.get({index})"),
            TypedExpr::ArrayEnumerate { array, .. } => write!(f, "{array}.enumerate()"),
            TypedExpr::ArrayConcat { left, right } => write!(f, "{left}.concat({right})"),
            TypedExpr::ArraySlice { array, start, end } => {
                write!(f, "{array}.slice({start}, {end})")
            }
            TypedExpr::ArrayFilter { array, f: keep } => write!(f, "{array}.filter({keep})"),
            TypedExpr::ArrayMap { array, f: map, .. } => write!(f, "{array}.map({map})"),
            TypedExpr::ArrayFold {
                array,
                init,
                f: step,
                ..
            } => write!(f, "{array}.fold({init}, {step})"),
            TypedExpr::ArrayAll { array, f: test } => write!(f, "{array}.all({test})"),
            TypedExpr::ArrayAny { array, f: test } => write!(f, "{array}.any({test})"),
            TypedExpr::ArrayFind { array, f: test, .. } => write!(f, "{array}.find({test})"),
            TypedExpr::Range { start, end } => write!(f, "range({start}, {end})"),
            TypedExpr::RangeInclusive { start, end } => {
                write!(f, "range_inclusive({start}, {end})")
            }
            TypedExpr::OptionMap { option, f: map, .. } => write!(f, "{option}.map({map})"),
            TypedExpr::OptionAndThen {
                option, f: then, ..
            } => {
                write!(f, "{option}.and_then({then})")
            }
            TypedExpr::IntToString { value } => write!(f, "{value}.to_string()"),
            TypedExpr::FloatToInt { value } => write!(f, "{value}.to_int()"),
            TypedExpr::IntToFloat { value } => write!(f, "{value}.to_float()"),
            TypedExpr::HtmlConcat { parts } => write_lines(f, "concat(", parts, ")"),
            TypedExpr::HtmlText { value } => write!(f, "text({:?})", value.as_str()),
            TypedExpr::HtmlEscape { expr } => write!(f, "escape({expr})"),
            TypedExpr::For {
                pattern,
                array,
                key,
                body,
                ..
            } => {
                write!(f, "for {pattern} in {array}")?;
                if let Some(key) = key {
                    write!(f, " key {key}")?;
                }
                f.write_str(" {")?;
                write!(Indent::new(f), "\n{body}")?;
                f.write_str("\n}")
            }
            TypedExpr::Element {
                element,
                attrs,
                children,
            } => {
                f.write_str("element(")?;
                {
                    let mut args = Indent::new(f);
                    write!(args, "\ntag: {:?},", element.as_str())?;
                    write!(args, "\nattrs: {attrs},")?;
                    if !element.is_void() {
                        write!(args, "\nchildren: {children},")?;
                    }
                }
                f.write_str("\n)")
            }
            TypedExpr::Asset { path } => write!(f, "asset!(\"/{}\")", path.as_str()),
            TypedExpr::State { initial, .. } => write!(f, "create_state({initial})"),
            TypedExpr::KeydownListener { handler } => {
                write!(f, "create_keydown_listener({handler})")
            }
            TypedExpr::Interval { period, handler } => {
                write!(f, "create_interval({period}, {handler})")
            }
            TypedExpr::Assert { condition, .. } => write!(f, "assert!({condition})"),
            TypedExpr::AssertEq { left, right, .. } => write!(f, "assert_eq!({left}, {right})"),
            TypedExpr::Lambda { params, body, typ } => {
                if let Type::Data(DataType::Function(function)) = typ {
                    write!(f, "{}", function.modifier)?;
                }
                f.write_str("|")?;
                for (i, (pattern, typ)) in params.iter().enumerate() {
                    let sep = if i > 0 { ", " } else { "" };
                    write!(f, "{sep}{pattern}: {typ}")?;
                }
                f.write_str("|")?;
                if let Type::Data(DataType::Function(function)) = typ {
                    write!(f, " -> {}", function.result)?;
                }
                f.write_str(" {")?;
                write!(Indent::new(f), "\n{body}")?;
                f.write_str("\n}")
            }
            TypedExpr::Apply { callee, args, .. } => {
                write!(f, "{}({})", callee.as_str(), join(args, ", "))
            }
            TypedExpr::Call {
                owner,
                function_name,
                type_args,
                args,
                rest,
                is_island_boundary: island,
                ..
            } => {
                if *island {
                    f.write_str("island ")?;
                }
                if let Some(owner) = owner {
                    write!(f, "{owner}::")?;
                }
                f.write_str(function_name.as_str())?;
                if !type_args.is_empty() {
                    write!(f, "[{}]", join(type_args.iter().map(|(_, typ)| typ), ", "))?;
                }
                f.write_str("(")?;
                let mut sep = "";
                for (name, value) in args {
                    write!(f, "{sep}{}: {value}", name.as_str())?;
                    sep = ", ";
                }
                if let Some((name, attrs)) = rest {
                    write!(f, "{sep}{}: {attrs}", name.as_str())?;
                }
                f.write_str(")")
            }
        }
    }
}
