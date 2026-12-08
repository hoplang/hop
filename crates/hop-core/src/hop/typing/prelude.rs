use super::{Type, TypeHead, TypedExpr};

pub const PRELUDE_SOURCE: &str = include_str!("prelude.hop");

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Primitive {
    IntToString,
    IntToFloat,
    FloatToInt,
    ArrayLength,
    ArrayIsEmpty,
    ArrayGet,
    ArrayEnumerate,
    ArrayConcat,
    ArraySlice,
    ArrayFilter,
    ArrayMap,
    ArrayAll,
    ArrayAny,
    ArrayFind,
    OptionIsSome,
    OptionIsNone,
    OptionUnwrapOr,
    OptionMap,
}

impl Primitive {
    pub fn of(owner: &TypeHead, name: &str) -> Option<Primitive> {
        match (owner, name) {
            (TypeHead::Int, "to_string") => Some(Primitive::IntToString),
            (TypeHead::Int, "to_float") => Some(Primitive::IntToFloat),
            (TypeHead::Float, "to_int") => Some(Primitive::FloatToInt),
            (TypeHead::Array, "len") => Some(Primitive::ArrayLength),
            (TypeHead::Array, "is_empty") => Some(Primitive::ArrayIsEmpty),
            (TypeHead::Array, "get") => Some(Primitive::ArrayGet),
            (TypeHead::Array, "enumerate") => Some(Primitive::ArrayEnumerate),
            (TypeHead::Array, "concat") => Some(Primitive::ArrayConcat),
            (TypeHead::Array, "slice") => Some(Primitive::ArraySlice),
            (TypeHead::Array, "filter") => Some(Primitive::ArrayFilter),
            (TypeHead::Array, "map") => Some(Primitive::ArrayMap),
            (TypeHead::Array, "all") => Some(Primitive::ArrayAll),
            (TypeHead::Array, "any") => Some(Primitive::ArrayAny),
            (TypeHead::Array, "find") => Some(Primitive::ArrayFind),
            (TypeHead::Option, "is_some") => Some(Primitive::OptionIsSome),
            (TypeHead::Option, "is_none") => Some(Primitive::OptionIsNone),
            (TypeHead::Option, "unwrap_or") => Some(Primitive::OptionUnwrapOr),
            (TypeHead::Option, "map") => Some(Primitive::OptionMap),
            _ => None,
        }
    }

    pub fn call(self, args: Vec<TypedExpr>, typ: Type) -> TypedExpr {
        let mut args = args.into_iter();
        let mut arg = || Box::new(args.next().expect("a call supplies every parameter"));
        match self {
            Primitive::IntToString => TypedExpr::IntToString { value: arg() },
            Primitive::IntToFloat => TypedExpr::IntToFloat { value: arg() },
            Primitive::FloatToInt => TypedExpr::FloatToInt { value: arg() },
            Primitive::ArrayLength => TypedExpr::ArrayLength { array: arg() },
            Primitive::ArrayIsEmpty => TypedExpr::ArrayIsEmpty { array: arg() },
            Primitive::ArrayGet => TypedExpr::ArrayGet {
                array: arg(),
                index: arg(),
                typ,
            },
            Primitive::ArrayEnumerate => TypedExpr::ArrayEnumerate { array: arg(), typ },
            Primitive::ArrayConcat => TypedExpr::ArrayConcat {
                left: arg(),
                right: arg(),
            },
            Primitive::ArraySlice => TypedExpr::ArraySlice {
                array: arg(),
                start: arg(),
                end: arg(),
            },
            Primitive::ArrayFilter => TypedExpr::ArrayFilter {
                array: arg(),
                f: arg(),
            },
            Primitive::ArrayMap => TypedExpr::ArrayMap {
                array: arg(),
                f: arg(),
                typ,
            },
            Primitive::ArrayAll => TypedExpr::ArrayAll {
                array: arg(),
                f: arg(),
            },
            Primitive::ArrayAny => TypedExpr::ArrayAny {
                array: arg(),
                f: arg(),
            },
            Primitive::ArrayFind => TypedExpr::ArrayFind {
                array: arg(),
                f: arg(),
                typ,
            },
            Primitive::OptionIsSome => TypedExpr::OptionIsSome { option: arg() },
            Primitive::OptionIsNone => TypedExpr::OptionIsNone { option: arg() },
            Primitive::OptionUnwrapOr => TypedExpr::OptionUnwrapOr {
                option: arg(),
                default: arg(),
                typ,
            },
            Primitive::OptionMap => TypedExpr::OptionMap {
                option: arg(),
                f: arg(),
                typ,
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::document::Document;
    use crate::document_id::DocumentId;
    use crate::hop::format;
    use crate::hop::parsing::parse;

    #[test]
    fn the_prelude_is_formatted() {
        let mut errors = Vec::new();
        let module = parse(
            Document::new(DocumentId::Prelude, PRELUDE_SOURCE.to_string()),
            &mut errors,
        );
        assert!(errors.is_empty(), "{errors:?}");
        assert_eq!(format(&module), PRELUDE_SOURCE);
    }
}
