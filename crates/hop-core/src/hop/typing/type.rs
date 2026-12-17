use core::fmt;
use std::collections::HashMap;

use crate::display::join;
use crate::document_id::DocumentId;
use crate::hop::parsing::{Bound, ParsedModifier};
use crate::symbols::type_name::TypeName;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    Data(DataType),
    Html(HtmlType),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct HtmlType;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FunctionType {
    pub modifier: Modifier,
    pub parameters: Vec<Type>,
    pub result: Box<Type>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Modifier {
    Pure,
    State,
    Mut,
    /// Only a declared function is a test, so no function type has it.
    Test,
}

impl Modifier {
    pub fn of(declared: Option<ParsedModifier>) -> Modifier {
        match declared {
            Some(ParsedModifier::State) => Modifier::State,
            Some(ParsedModifier::Mut) => Modifier::Mut,
            Some(ParsedModifier::Test) => Modifier::Test,
            None => Modifier::Pure,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DataType {
    String,
    Bool,
    Int,
    Float,
    Array(Box<DataType>),
    Option(Box<DataType>),
    Tuple(Vec<DataType>),
    Named {
        module: DocumentId,
        name: TypeName,
    },
    Function(FunctionType),
    /// A type parameter of the function or impl around it, and the bound
    /// it is declared with.
    Param(TypeName, Option<Bound>),
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum TypeHead {
    Int,
    Float,
    String,
    Bool,
    Array,
    Option,
    Named { module: DocumentId, name: TypeName },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ComparableType {
    Int,
    Float,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NumericType {
    Int,
    Float,
}

impl Type {
    pub const STRING: Type = Type::Data(DataType::String);
    pub const BOOL: Type = Type::Data(DataType::Bool);
    pub const INT: Type = Type::Data(DataType::Int);
    pub const FLOAT: Type = Type::Data(DataType::Float);
    pub const HTML: Type = Type::Html(HtmlType);
    pub const UNIT: Type = Type::Data(DataType::Tuple(Vec::new()));

    pub fn array(element: DataType) -> Type {
        Type::Data(DataType::Array(Box::new(element)))
    }

    pub fn option(element: DataType) -> Type {
        Type::Data(DataType::Option(Box::new(element)))
    }

    pub fn as_data(&self) -> Option<&DataType> {
        match self {
            Type::Data(data) => Some(data),
            Type::Html(_) => None,
        }
    }

    pub fn renders_html(&self) -> bool {
        match self {
            Type::Data(DataType::Function(function)) => function.result.renders_html(),
            Type::Data(_) => false,
            Type::Html(_) => true,
        }
    }

    pub fn as_comparable_type(&self) -> Option<ComparableType> {
        self.as_data()?.as_comparable_type()
    }

    pub fn as_numeric_type(&self) -> Option<NumericType> {
        self.as_data()?.as_numeric_type()
    }

    pub fn is_matchable(&self) -> bool {
        match self {
            Type::Data(
                DataType::Bool
                | DataType::String
                | DataType::Int
                | DataType::Option(_)
                | DataType::Tuple(_)
                | DataType::Named { .. },
            ) => true,
            Type::Data(
                DataType::Float | DataType::Array(_) | DataType::Function(_) | DataType::Param(..),
            )
            | Type::Html(_) => false,
        }
    }

    pub fn bind(&self, actual: &Type, bindings: &mut HashMap<TypeName, DataType>) -> bool {
        match (self, actual) {
            (Type::Data(declared), Type::Data(actual)) => declared.bind(actual, bindings),
            (Type::Html(_), Type::Html(_)) => true,
            (Type::Data(_), Type::Html(_)) | (Type::Html(_), Type::Data(_)) => false,
        }
    }

    pub fn substitute(&self, bindings: &HashMap<TypeName, DataType>) -> Option<Type> {
        match self {
            Type::Data(data) => Some(Type::Data(data.substitute(bindings)?)),
            Type::Html(html) => Some(Type::Html(html.clone())),
        }
    }

    pub fn collect_params(&self, found: &mut Vec<TypeName>) {
        match self {
            Type::Data(data) => data.collect_params(found),
            Type::Html(_) => {}
        }
    }
}

impl DataType {
    pub fn as_comparable_type(&self) -> Option<ComparableType> {
        match self {
            DataType::Int => Some(ComparableType::Int),
            DataType::Float => Some(ComparableType::Float),
            DataType::Bool
            | DataType::String
            | DataType::Array(_)
            | DataType::Option(_)
            | DataType::Tuple(_)
            | DataType::Named { .. }
            | DataType::Function(_)
            | DataType::Param(..) => None,
        }
    }

    pub fn as_numeric_type(&self) -> Option<NumericType> {
        match self {
            DataType::Int => Some(NumericType::Int),
            DataType::Float => Some(NumericType::Float),
            DataType::Bool
            | DataType::String
            | DataType::Array(_)
            | DataType::Option(_)
            | DataType::Tuple(_)
            | DataType::Named { .. }
            | DataType::Function(_)
            | DataType::Param(..) => None,
        }
    }

    pub fn bind(&self, actual: &DataType, bindings: &mut HashMap<TypeName, DataType>) -> bool {
        match (self, actual) {
            (DataType::Param(name, _), _) => match bindings.get(name) {
                Some(bound) => bound == actual,
                None => {
                    bindings.insert(name.clone(), actual.clone());
                    true
                }
            },
            (DataType::Array(declared), DataType::Array(actual))
            | (DataType::Option(declared), DataType::Option(actual)) => {
                declared.bind(actual, bindings)
            }
            (DataType::Tuple(declared), DataType::Tuple(actual)) => {
                declared.len() == actual.len()
                    && declared
                        .iter()
                        .zip(actual)
                        .all(|(declared, actual)| declared.bind(actual, bindings))
            }
            (DataType::Function(declared), DataType::Function(actual)) => {
                declared.modifier == actual.modifier
                    && declared.parameters.len() == actual.parameters.len()
                    && declared
                        .parameters
                        .iter()
                        .zip(&actual.parameters)
                        .all(|(declared, actual)| declared.bind(actual, bindings))
                    && declared.result.bind(&actual.result, bindings)
            }
            _ => self == actual,
        }
    }

    pub fn substitute(&self, bindings: &HashMap<TypeName, DataType>) -> Option<DataType> {
        Some(match self {
            DataType::Param(name, _) => bindings.get(name)?.clone(),
            DataType::Array(element) => DataType::Array(Box::new(element.substitute(bindings)?)),
            DataType::Option(element) => DataType::Option(Box::new(element.substitute(bindings)?)),
            DataType::Tuple(elements) => DataType::Tuple(
                elements
                    .iter()
                    .map(|element| element.substitute(bindings))
                    .collect::<Option<_>>()?,
            ),
            DataType::Function(function) => DataType::Function(FunctionType {
                modifier: function.modifier,
                parameters: function
                    .parameters
                    .iter()
                    .map(|parameter| parameter.substitute(bindings))
                    .collect::<Option<_>>()?,
                result: Box::new(function.result.substitute(bindings)?),
            }),
            DataType::String
            | DataType::Bool
            | DataType::Int
            | DataType::Float
            | DataType::Named { .. } => self.clone(),
        })
    }

    pub fn collect_params(&self, found: &mut Vec<TypeName>) {
        match self {
            DataType::Param(name, _) => found.push(name.clone()),
            DataType::Array(element) | DataType::Option(element) => element.collect_params(found),
            DataType::Tuple(elements) => {
                for element in elements {
                    element.collect_params(found);
                }
            }
            DataType::Function(function) => {
                for parameter in &function.parameters {
                    parameter.collect_params(found);
                }
                function.result.collect_params(found);
            }
            DataType::String
            | DataType::Bool
            | DataType::Int
            | DataType::Float
            | DataType::Named { .. } => {}
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::Data(data) => write!(f, "{data}"),
            Type::Html(html) => write!(f, "{html}"),
        }
    }
}

impl fmt::Display for HtmlType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Html")
    }
}

impl fmt::Display for Modifier {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Modifier::Pure => "",
            Modifier::State => "state ",
            Modifier::Mut => "mut ",
            Modifier::Test => "test ",
        })
    }
}

impl fmt::Display for DataType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            DataType::String => f.write_str("String"),
            DataType::Float => f.write_str("Float"),
            DataType::Int => f.write_str("Int"),
            DataType::Bool => f.write_str("Bool"),
            DataType::Array(element) => write!(f, "Array[{element}]"),
            DataType::Option(element) => write!(f, "Option[{element}]"),
            DataType::Tuple(elements) => write!(f, "Tuple[{}]", join(elements, ", ")),
            DataType::Named { name, .. } => f.write_str(name.as_str()),
            DataType::Param(name, _) => f.write_str(name.as_str()),
            DataType::Function(function) => {
                f.write_str(match function.modifier {
                    Modifier::Pure => "Fn[",
                    Modifier::State => "StateFn[",
                    Modifier::Mut => "MutFn[",
                    Modifier::Test => unreachable!("no function type is a test"),
                })?;
                for parameter in &function.parameters {
                    write!(f, "{parameter}, ")?;
                }
                write!(f, "{}]", function.result)
            }
        }
    }
}

impl fmt::Display for TypeHead {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TypeHead::Int => f.write_str("Int"),
            TypeHead::Float => f.write_str("Float"),
            TypeHead::String => f.write_str("String"),
            TypeHead::Bool => f.write_str("Bool"),
            TypeHead::Array => f.write_str("Array"),
            TypeHead::Option => f.write_str("Option"),
            TypeHead::Named { name, .. } => f.write_str(name.as_str()),
        }
    }
}
