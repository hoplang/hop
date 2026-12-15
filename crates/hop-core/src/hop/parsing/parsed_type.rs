use std::fmt::{self, Display};

use crate::display::join;
use crate::document::DocumentRange;
use crate::html::HtmlElementKind;
use crate::symbols::attribute_name::AttributeName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;

#[derive(Debug, Clone)]
pub enum ParsedType {
    String {
        range: DocumentRange,
    },
    Bool {
        range: DocumentRange,
    },
    Int {
        range: DocumentRange,
    },
    Float {
        range: DocumentRange,
    },
    Html {
        range: DocumentRange,
    },
    Array {
        element: Box<ParsedType>,
        range: DocumentRange,
    },
    Option {
        element: Box<ParsedType>,
        range: DocumentRange,
    },
    Tuple {
        elements: Vec<ParsedType>,
        range: DocumentRange,
    },
    Named {
        name: TypeName,
        range: DocumentRange,
    },
    Function {
        modifier: Option<ParsedModifier>,
        parameters: Vec<ParsedType>,
        result: Box<ParsedType>,
        range: DocumentRange,
    },
}

#[derive(Debug, Clone)]
pub enum ParsedRow {
    Params {
        function: FunctionName,
        function_range: DocumentRange,
        range: DocumentRange,
    },
    Element {
        element: HtmlElementKind,
        range: DocumentRange,
    },
    Omit {
        row: Box<ParsedRow>,
        names: Vec<(AttributeName, DocumentRange)>,
        range: DocumentRange,
    },
}

impl ParsedRow {
    pub fn range(&self) -> &DocumentRange {
        match self {
            ParsedRow::Params { range, .. }
            | ParsedRow::Element { range, .. }
            | ParsedRow::Omit { range, .. } => range,
        }
    }

    pub fn base(&self) -> &ParsedRow {
        match self {
            ParsedRow::Omit { row, .. } => row.base(),
            ParsedRow::Params { .. } | ParsedRow::Element { .. } => self,
        }
    }
}

impl Display for ParsedRow {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ParsedRow::Params { function, .. } => write!(f, "Params[{}]", function.as_str()),
            ParsedRow::Element { element, .. } => f.write_str(&element.params_name()),
            ParsedRow::Omit { row, names, .. } => {
                write!(f, "Omit[{row}")?;
                for (name, _) in names {
                    write!(f, ", \"{}\"", name.as_str())?;
                }
                f.write_str("]")
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParsedModifier {
    State,
    Mut,
    /// Only a function declaration is a test, never a lambda or a type.
    Test,
}

impl ParsedModifier {
    pub fn as_str(self) -> &'static str {
        match self {
            ParsedModifier::State => "state",
            ParsedModifier::Mut => "mut",
            ParsedModifier::Test => "test",
        }
    }
}

/// What a type parameter requires of the types it stands for, e.g. the
/// `Storable` of `T: Storable`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Bound {
    /// A state can hold a value of the type: it holds no function.
    Storable,
}

impl Bound {
    pub fn parse(name: &str) -> Option<Bound> {
        match name {
            "Storable" => Some(Bound::Storable),
            _ => None,
        }
    }

    pub fn as_str(self) -> &'static str {
        match self {
            Bound::Storable => "Storable",
        }
    }
}

impl ParsedType {
    pub fn range(&self) -> &DocumentRange {
        match self {
            ParsedType::String { range }
            | ParsedType::Bool { range }
            | ParsedType::Int { range }
            | ParsedType::Float { range }
            | ParsedType::Html { range }
            | ParsedType::Array { range, .. }
            | ParsedType::Option { range, .. }
            | ParsedType::Tuple { range, .. }
            | ParsedType::Named { range, .. }
            | ParsedType::Function { range, .. } => range,
        }
    }
}

impl Display for ParsedType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ParsedType::String { .. } => f.write_str("String"),
            ParsedType::Bool { .. } => f.write_str("Bool"),
            ParsedType::Int { .. } => f.write_str("Int"),
            ParsedType::Float { .. } => f.write_str("Float"),
            ParsedType::Html { .. } => f.write_str("Html"),
            ParsedType::Option { element, .. } => write!(f, "Option[{element}]"),
            ParsedType::Array { element, .. } => write!(f, "Array[{element}]"),
            ParsedType::Tuple { elements, .. } => write!(f, "Tuple[{}]", join(elements, ", ")),
            ParsedType::Named { name, .. } => write!(f, "{name}"),
            ParsedType::Function {
                modifier,
                parameters,
                result,
                ..
            } => {
                f.write_str(match modifier {
                    None => "Fn[",
                    Some(ParsedModifier::State) => "StateFn[",
                    Some(ParsedModifier::Mut) => "MutFn[",
                    Some(ParsedModifier::Test) => {
                        unreachable!("the parser has no test function type")
                    }
                })?;
                for parameter in parameters {
                    write!(f, "{parameter}, ")?;
                }
                write!(f, "{result}]")
            }
        }
    }
}
