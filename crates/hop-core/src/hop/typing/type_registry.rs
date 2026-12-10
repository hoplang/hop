use std::collections::HashMap;
use std::fmt::{self, Display};

use super::match_types::{MatchTypes, TypeShape};
use super::prelude::Primitive;
use super::r#type::{DataType, TypeHead};
use super::type_env::FunctionSignature;
use crate::display::{write_lines, write_variant};
use crate::document::DocumentRange;
use crate::document_id::DocumentId;
use crate::symbols::field_name::FieldName;
use crate::symbols::function_name::FunctionName;
use crate::symbols::type_name::TypeName;

#[derive(Debug, Clone)]
pub struct RecordField {
    pub name: FieldName,
    pub typ: DataType,
}

#[derive(Debug, Clone)]
pub struct EnumVariant {
    pub name: TypeName,
    pub fields: Vec<RecordField>,
}

#[derive(Debug, Clone)]
pub enum TypeDef {
    Record { fields: Vec<RecordField> },
    Enum { variants: Vec<EnumVariant> },
}

/// A `DataType` with named types resolved to their registry definition.
/// Resolution is exactly one level deep, fields and variants carry
/// unresolved types.
#[derive(Debug, Clone, Copy)]
pub enum ResolvedType<'a> {
    String,
    Bool,
    Int,
    Float,
    Array,
    Function,
    Param,
    Option(&'a DataType),
    Tuple(&'a [DataType]),
    Record {
        name: &'a TypeName,
        fields: &'a [RecordField],
    },
    Enum {
        name: &'a TypeName,
        variants: &'a [EnumVariant],
    },
}

#[derive(Debug, Clone)]
pub struct AssociatedFunction {
    pub signature: Option<FunctionSignature>,
    pub definition_range: DocumentRange,
    pub is_pub: bool,
    pub is_method: bool,
    pub primitive: Option<Primitive>,
}

#[derive(Debug, Clone, Default)]
pub struct TypeRegistry {
    defs: HashMap<DocumentId, HashMap<TypeName, TypeDef>>,
    associated: HashMap<TypeHead, HashMap<FunctionName, AssociatedFunction>>,
}

impl TypeRegistry {
    pub fn remove_module(&mut self, module: &DocumentId) {
        self.defs.remove(module);
        for functions in self.associated.values_mut() {
            functions.retain(|_, function| function.definition_range.document_id() != module);
        }
    }

    pub fn insert(&mut self, module: DocumentId, name: TypeName, def: TypeDef) {
        self.defs.entry(module).or_default().insert(name, def);
    }

    pub fn insert_associated_function(
        &mut self,
        owner: TypeHead,
        name: FunctionName,
        function: AssociatedFunction,
    ) {
        self.associated
            .entry(owner)
            .or_default()
            .insert(name, function);
    }

    pub fn associated_function(
        &self,
        owner: &TypeHead,
        name: &FunctionName,
    ) -> Option<&AssociatedFunction> {
        self.associated.get(owner)?.get(name)
    }

    /// Every definition, sorted by module and then by name so that callers
    /// iterating the unordered maps get a deterministic order.
    pub fn iter(&self) -> impl Iterator<Item = (&DocumentId, &TypeName, &TypeDef)> {
        let mut defs: Vec<_> = self
            .defs
            .iter()
            .flat_map(|(module, defs)| defs.iter().map(move |(name, def)| (module, name, def)))
            .collect();
        defs.sort_by(|(m1, n1, _), (m2, n2, _)| m1.cmp(m2).then_with(|| n1.cmp(n2)));
        defs.into_iter()
    }

    /// Record definitions across all modules, sorted by name.
    pub fn records(&self) -> impl Iterator<Item = (&TypeName, &[RecordField])> {
        let mut records: Vec<_> = self
            .iter()
            .filter_map(|(_, name, def)| match def {
                TypeDef::Record { fields } => Some((name, fields.as_slice())),
                TypeDef::Enum { .. } => None,
            })
            .collect();
        records.sort_by_key(|(name, _)| *name);
        records.into_iter()
    }

    /// Enum definitions across all modules, sorted by name.
    pub fn enums(&self) -> impl Iterator<Item = (&TypeName, &[EnumVariant])> {
        let mut enums: Vec<_> = self
            .iter()
            .filter_map(|(_, name, def)| match def {
                TypeDef::Enum { variants } => Some((name, variants.as_slice())),
                TypeDef::Record { .. } => None,
            })
            .collect();
        enums.sort_by_key(|(name, _)| *name);
        enums.into_iter()
    }

    pub fn resolve<'a>(&'a self, typ: &'a DataType) -> Option<ResolvedType<'a>> {
        match typ {
            DataType::String => Some(ResolvedType::String),
            DataType::Bool => Some(ResolvedType::Bool),
            DataType::Int => Some(ResolvedType::Int),
            DataType::Float => Some(ResolvedType::Float),
            DataType::Array(_) => Some(ResolvedType::Array),
            DataType::Option(inner) => Some(ResolvedType::Option(inner)),
            DataType::Tuple(elements) => Some(ResolvedType::Tuple(elements)),
            DataType::Named { module, name } => match self.defs.get(module)?.get(name)? {
                TypeDef::Record { fields } => Some(ResolvedType::Record { name, fields }),
                TypeDef::Enum { variants } => Some(ResolvedType::Enum { name, variants }),
            },
            DataType::Function(_) => Some(ResolvedType::Function),
            DataType::Param(_) => Some(ResolvedType::Param),
        }
    }

    pub fn is_data(&self, typ: &DataType) -> bool {
        fn is_data<'a>(
            registry: &'a TypeRegistry,
            typ: &'a DataType,
            visiting: &mut Vec<(&'a DocumentId, &'a TypeName)>,
        ) -> bool {
            match typ {
                DataType::String | DataType::Bool | DataType::Int | DataType::Float => true,
                DataType::Array(element) | DataType::Option(element) => {
                    is_data(registry, element, visiting)
                }
                DataType::Tuple(elements) => {
                    (elements.iter()).all(|element| is_data(registry, element, visiting))
                }
                DataType::Named { module, name } => {
                    if visiting.contains(&(module, name)) {
                        return true;
                    }
                    visiting.push((module, name));
                    let data = match registry.defs.get(module).and_then(|defs| defs.get(name)) {
                        Some(TypeDef::Record { fields }) => {
                            (fields.iter()).all(|field| is_data(registry, &field.typ, visiting))
                        }
                        Some(TypeDef::Enum { variants }) => (variants.iter())
                            .flat_map(|variant| &variant.fields)
                            .all(|field| is_data(registry, &field.typ, visiting)),
                        None => true,
                    };
                    visiting.pop();
                    data
                }
                DataType::Function(_) | DataType::Param(_) => false,
            }
        }
        is_data(self, typ, &mut Vec::new())
    }

    pub fn inequatable_part<'a>(
        &'a self,
        typ: &'a DataType,
    ) -> Option<(Option<(&'a TypeName, &'a FieldName)>, &'a DataType)> {
        fn find<'a>(
            registry: &'a TypeRegistry,
            typ: &'a DataType,
            field: Option<(&'a TypeName, &'a FieldName)>,
            visiting: &mut Vec<(&'a DocumentId, &'a TypeName)>,
        ) -> Option<(Option<(&'a TypeName, &'a FieldName)>, &'a DataType)> {
            match typ {
                DataType::String | DataType::Bool | DataType::Int => None,
                DataType::Float | DataType::Function(_) | DataType::Param(_) => Some((field, typ)),
                DataType::Array(element) | DataType::Option(element) => {
                    find(registry, element, field, visiting)
                }
                DataType::Tuple(elements) => {
                    (elements.iter()).find_map(|element| find(registry, element, field, visiting))
                }
                DataType::Named { module, name } => {
                    if visiting.contains(&(module, name)) {
                        return None;
                    }
                    visiting.push((module, name));
                    let fields: Vec<&RecordField> =
                        match registry.defs.get(module).and_then(|defs| defs.get(name)) {
                            Some(TypeDef::Record { fields }) => fields.iter().collect(),
                            Some(TypeDef::Enum { variants }) => (variants.iter())
                                .flat_map(|variant| &variant.fields)
                                .collect(),
                            None => Vec::new(),
                        };
                    let part = (fields.into_iter()).find_map(|record_field| {
                        find(
                            registry,
                            &record_field.typ,
                            Some((name, &record_field.name)),
                            visiting,
                        )
                    });
                    visiting.pop();
                    part
                }
            }
        }
        find(self, typ, None, &mut Vec::new())
    }
}

impl MatchTypes for TypeRegistry {
    type Type = DataType;

    fn shape<'a>(&'a self, typ: &'a DataType) -> TypeShape<'a, DataType> {
        let resolved = self.resolve(typ).expect("named type must be registered");
        match resolved {
            ResolvedType::Bool => TypeShape::Bool,
            ResolvedType::Option(inner) => TypeShape::Option(inner),
            ResolvedType::Tuple(elements) => TypeShape::Tuple(elements),
            ResolvedType::Record { name, fields } => TypeShape::Record {
                name,
                fields: fields
                    .iter()
                    .map(|field| (&field.name, &field.typ))
                    .collect(),
            },
            ResolvedType::Enum { name, variants } => TypeShape::Enum {
                name,
                variants: variants
                    .iter()
                    .map(|variant| {
                        let fields = variant
                            .fields
                            .iter()
                            .map(|field| (&field.name, &field.typ))
                            .collect();
                        (&variant.name, fields)
                    })
                    .collect(),
            },
            ResolvedType::String
            | ResolvedType::Int
            | ResolvedType::Float
            | ResolvedType::Array
            | ResolvedType::Function
            | ResolvedType::Param => TypeShape::Unmatchable,
        }
    }
}

impl Display for RecordField {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.name.as_str(), self.typ)
    }
}

impl Display for EnumVariant {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write_variant(f, self.name.as_str(), &self.fields)
    }
}

/// The definitions in order, separated by blank lines.
impl Display for TypeRegistry {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let defs = self
            .iter()
            .filter(|(module, _, _)| **module != DocumentId::Prelude);
        for (i, (_, name, def)) in defs.enumerate() {
            if i > 0 {
                writeln!(f)?;
            }
            match def {
                TypeDef::Record { fields } => {
                    write_lines(f, format_args!("record {} {{", name.as_str()), fields, "}")?;
                }
                TypeDef::Enum { variants } => {
                    write_lines(f, format_args!("enum {} {{", name.as_str()), variants, "}")?;
                }
            }
            writeln!(f)?;
        }
        Ok(())
    }
}
