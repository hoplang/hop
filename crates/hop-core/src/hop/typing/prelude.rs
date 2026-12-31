use super::{Type, TypeHead, TypedExpr};

pub const PRELUDE_SOURCE: &str = include_str!("prelude.hop");

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Primitive {
    IntToString,
    IntToFloat,
    FloatToInt,
    StringConcat,
    StringContains,
    StringStartsWith,
    StringEndsWith,
    StringEncodeUriComponent,
    StringLength,
    StringSlice,
    ArrayLength,
    ArrayIsEmpty,
    ArrayGet,
    ArrayEnumerate,
    ArrayConcat,
    ArraySlice,
    ArrayFilter,
    ArrayMap,
    ArrayFold,
    ArrayAll,
    ArrayAny,
    ArrayFind,
    OptionMap,
    OptionAndThen,
    CreateState,
    CreateInterval,
    CreateKeydownListener,
}

impl Primitive {
    pub fn of(owner: &TypeHead, name: &str) -> Option<Primitive> {
        match (owner, name) {
            (TypeHead::Int, "to_string") => Some(Primitive::IntToString),
            (TypeHead::Int, "to_float") => Some(Primitive::IntToFloat),
            (TypeHead::Float, "to_int") => Some(Primitive::FloatToInt),
            (TypeHead::String, "concat") => Some(Primitive::StringConcat),
            (TypeHead::String, "contains") => Some(Primitive::StringContains),
            (TypeHead::String, "starts_with") => Some(Primitive::StringStartsWith),
            (TypeHead::String, "ends_with") => Some(Primitive::StringEndsWith),
            (TypeHead::String, "encode_uri_component") => Some(Primitive::StringEncodeUriComponent),
            (TypeHead::String, "len") => Some(Primitive::StringLength),
            (TypeHead::String, "slice") => Some(Primitive::StringSlice),
            (TypeHead::Array, "len") => Some(Primitive::ArrayLength),
            (TypeHead::Array, "is_empty") => Some(Primitive::ArrayIsEmpty),
            (TypeHead::Array, "get") => Some(Primitive::ArrayGet),
            (TypeHead::Array, "enumerate") => Some(Primitive::ArrayEnumerate),
            (TypeHead::Array, "concat") => Some(Primitive::ArrayConcat),
            (TypeHead::Array, "slice") => Some(Primitive::ArraySlice),
            (TypeHead::Array, "filter") => Some(Primitive::ArrayFilter),
            (TypeHead::Array, "map") => Some(Primitive::ArrayMap),
            (TypeHead::Array, "fold") => Some(Primitive::ArrayFold),
            (TypeHead::Array, "all") => Some(Primitive::ArrayAll),
            (TypeHead::Array, "any") => Some(Primitive::ArrayAny),
            (TypeHead::Array, "find") => Some(Primitive::ArrayFind),
            (TypeHead::Option, "map") => Some(Primitive::OptionMap),
            (TypeHead::Option, "and_then") => Some(Primitive::OptionAndThen),
            _ => None,
        }
    }

    /// The primitive that a function of the prelude without an owner or a
    /// body is.
    pub fn of_function(name: &str) -> Option<Primitive> {
        match name {
            "create_state" => Some(Primitive::CreateState),
            "create_interval" => Some(Primitive::CreateInterval),
            "create_keydown_listener" => Some(Primitive::CreateKeydownListener),
            _ => None,
        }
    }

    pub fn call(self, args: &[TypedExpr], typ: Type) -> TypedExpr {
        let mut args = args.iter();
        let mut arg = || {
            Box::new(
                args.next()
                    .expect("a call supplies every parameter")
                    .clone(),
            )
        };
        match self {
            Primitive::IntToString => TypedExpr::IntToString { value: arg() },
            Primitive::IntToFloat => TypedExpr::IntToFloat { value: arg() },
            Primitive::FloatToInt => TypedExpr::FloatToInt { value: arg() },
            Primitive::StringConcat => TypedExpr::StringConcat {
                parts: vec![*arg(), *arg()],
            },
            Primitive::StringContains => TypedExpr::StringContains {
                string: arg(),
                other: arg(),
            },
            Primitive::StringStartsWith => TypedExpr::StringStartsWith {
                string: arg(),
                other: arg(),
            },
            Primitive::StringEndsWith => TypedExpr::StringEndsWith {
                string: arg(),
                other: arg(),
            },
            Primitive::StringEncodeUriComponent => {
                TypedExpr::StringEncodeUriComponent { string: arg() }
            }
            Primitive::StringLength => TypedExpr::StringLength { string: arg() },
            Primitive::StringSlice => TypedExpr::StringSlice {
                string: arg(),
                start: arg(),
                end: arg(),
            },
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
            Primitive::ArrayFold => TypedExpr::ArrayFold {
                array: arg(),
                init: arg(),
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
            Primitive::OptionMap => TypedExpr::OptionMap {
                option: arg(),
                f: arg(),
                typ,
            },
            Primitive::OptionAndThen => TypedExpr::OptionAndThen {
                option: arg(),
                f: arg(),
                typ,
            },
            Primitive::CreateState => TypedExpr::State {
                initial: arg(),
                typ,
            },
            Primitive::CreateInterval => TypedExpr::Interval {
                period: arg(),
                handler: arg(),
            },
            Primitive::CreateKeydownListener => TypedExpr::KeydownListener { handler: arg() },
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
