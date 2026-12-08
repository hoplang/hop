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
