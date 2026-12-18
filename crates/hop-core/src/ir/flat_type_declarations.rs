use crate::document::CheapString;
use crate::hop::typing::{MatchTypes, TypeShape};
use crate::ir::flat_type::{FlatDataType, FlatSignature, FlatType, IrModifier};
use crate::symbols::field_name::FieldName;
use crate::symbols::type_name::TypeName;

#[derive(Debug, Clone, Default)]
pub struct FlatTypeDeclarations {
    pub records: Vec<FlatRecord>,
    pub enums: Vec<FlatEnum>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct FlatRecord {
    pub name: TypeName,
    pub fields: Vec<FlatField>,
}

impl FlatRecord {
    pub fn pointer_event() -> FlatRecord {
        let callback = FlatDataType::Function(FlatSignature {
            modifier: IrModifier::Mut,
            parameters: Vec::new(),
            result: Box::new(FlatType::Data(FlatDataType::UNIT)),
        });
        let fields = [
            ("shift_key", FlatDataType::Bool),
            ("ctrl_key", FlatDataType::Bool),
            ("alt_key", FlatDataType::Bool),
            ("meta_key", FlatDataType::Bool),
            ("prevent_default", callback.clone()),
            ("stop_propagation", callback),
        ];
        FlatRecord {
            name: TypeName::new(CheapString::new("PointerEvent".to_string()))
                .expect("PointerEvent is a type name"),
            fields: fields
                .into_iter()
                .map(|(name, typ)| FlatField {
                    name: FieldName::new(CheapString::new(name.to_string()))
                        .expect("the fields of PointerEvent have field names"),
                    typ,
                })
                .collect(),
        }
    }

    pub fn keyboard_event() -> FlatRecord {
        let callback = FlatDataType::Function(FlatSignature {
            modifier: IrModifier::Mut,
            parameters: Vec::new(),
            result: Box::new(FlatType::Data(FlatDataType::UNIT)),
        });
        let fields = [
            ("key", FlatDataType::String),
            ("code", FlatDataType::String),
            ("shift_key", FlatDataType::Bool),
            ("ctrl_key", FlatDataType::Bool),
            ("alt_key", FlatDataType::Bool),
            ("meta_key", FlatDataType::Bool),
            ("repeat", FlatDataType::Bool),
            ("is_composing", FlatDataType::Bool),
            ("prevent_default", callback.clone()),
            ("stop_propagation", callback),
        ];
        FlatRecord {
            name: TypeName::new(CheapString::new("KeyboardEvent".to_string()))
                .expect("KeyboardEvent is a type name"),
            fields: fields
                .into_iter()
                .map(|(name, typ)| FlatField {
                    name: FieldName::new(CheapString::new(name.to_string()))
                        .expect("the fields of KeyboardEvent have field names"),
                    typ,
                })
                .collect(),
        }
    }

    pub fn focus_event() -> FlatRecord {
        FlatRecord {
            name: TypeName::new(CheapString::new("FocusEvent".to_string()))
                .expect("FocusEvent is a type name"),
            fields: vec![FlatField {
                name: FieldName::new(CheapString::new("stop_propagation".to_string()))
                    .expect("stop_propagation is a field name"),
                typ: FlatDataType::Function(FlatSignature {
                    modifier: IrModifier::Mut,
                    parameters: Vec::new(),
                    result: Box::new(FlatType::Data(FlatDataType::UNIT)),
                }),
            }],
        }
    }

    pub fn input_event() -> FlatRecord {
        FlatRecord {
            name: TypeName::new(CheapString::new("InputEvent".to_string()))
                .expect("InputEvent is a type name"),
            fields: [
                ("data", FlatDataType::Option(Box::new(FlatDataType::String))),
                ("input_type", FlatDataType::String),
                ("is_composing", FlatDataType::Bool),
                ("target_value", FlatDataType::String),
                ("target_checked", FlatDataType::Bool),
            ]
            .into_iter()
            .map(|(name, typ)| FlatField {
                name: FieldName::new(CheapString::new(name.to_string()))
                    .expect("the fields of InputEvent have field names"),
                typ,
            })
            .collect(),
        }
    }
}

#[derive(Debug, Clone)]
pub struct FlatEnum {
    pub name: TypeName,
    pub variants: Vec<FlatVariant>,
}

#[derive(Debug, Clone)]
pub struct FlatVariant {
    pub name: TypeName,
    pub fields: Vec<FlatField>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct FlatField {
    pub name: FieldName,
    pub typ: FlatDataType,
}

impl FlatTypeDeclarations {
    pub fn record(&self, name: &TypeName) -> Option<&FlatRecord> {
        self.records.iter().find(|record| record.name == *name)
    }

    pub fn enumeration(&self, name: &TypeName) -> Option<&FlatEnum> {
        self.enums
            .iter()
            .find(|enumeration| enumeration.name == *name)
    }
}

impl FlatTypeDeclarations {
    pub fn holds_closure(&self, typ: &FlatDataType) -> bool {
        self.holds(typ, false)
    }

    pub fn is_equatable(&self, typ: &FlatDataType) -> bool {
        !self.holds(typ, true)
    }

    fn holds(&self, typ: &FlatDataType, float: bool) -> bool {
        fn holds<'a>(
            declarations: &'a FlatTypeDeclarations,
            typ: &'a FlatDataType,
            float: bool,
            visiting: &mut Vec<&'a TypeName>,
        ) -> bool {
            match typ {
                FlatDataType::String | FlatDataType::Bool | FlatDataType::Int => false,
                FlatDataType::Float => float,
                FlatDataType::Array(element) | FlatDataType::Option(element) => {
                    holds(declarations, element, float, visiting)
                }
                FlatDataType::Tuple(elements) => elements
                    .iter()
                    .any(|element| holds(declarations, element, float, visiting)),
                FlatDataType::Record(name) | FlatDataType::Enum(name) => {
                    if visiting.contains(&name) {
                        return false;
                    }
                    visiting.push(name);
                    let record = declarations.record(name).into_iter();
                    let enumeration = declarations.enumeration(name).into_iter();
                    let held = record
                        .flat_map(|record| &record.fields)
                        .chain(
                            enumeration
                                .flat_map(|enumeration| &enumeration.variants)
                                .flat_map(|variant| &variant.fields),
                        )
                        .any(|field| holds(declarations, &field.typ, float, visiting));
                    visiting.pop();
                    held
                }
                FlatDataType::Function(_) => true,
            }
        }
        holds(self, typ, float, &mut Vec::new())
    }
}

fn field_shapes(fields: &[FlatField]) -> Vec<(&FieldName, &FlatDataType)> {
    fields
        .iter()
        .map(|field| (&field.name, &field.typ))
        .collect()
}

impl MatchTypes for FlatTypeDeclarations {
    type Type = FlatDataType;

    fn shape<'a>(&'a self, typ: &'a FlatDataType) -> TypeShape<'a, FlatDataType> {
        match typ {
            FlatDataType::Bool => TypeShape::Bool,
            FlatDataType::Option(inner) => TypeShape::Option(inner),
            FlatDataType::Tuple(elements) => TypeShape::Tuple(elements),
            FlatDataType::Record(name) => {
                let record = self.record(name).expect("record must be declared");
                TypeShape::Record {
                    name: &record.name,
                    fields: field_shapes(&record.fields),
                }
            }
            FlatDataType::Enum(name) => {
                let enumeration = self.enumeration(name).expect("enum must be declared");
                TypeShape::Enum {
                    name: &enumeration.name,
                    variants: enumeration
                        .variants
                        .iter()
                        .map(|variant| (&variant.name, field_shapes(&variant.fields)))
                        .collect(),
                }
            }
            FlatDataType::String | FlatDataType::Int => TypeShape::Literal,
            FlatDataType::Float | FlatDataType::Array(_) | FlatDataType::Function(_) => {
                TypeShape::Unmatchable
            }
        }
    }
}

#[cfg(test)]
mod test_support {

    use crate::display::{write_lines, write_variant};
    use std::fmt;

    use super::FlatEnum;
    use super::FlatField;
    use super::FlatRecord;
    use super::FlatTypeDeclarations;
    use super::FlatVariant;

    impl fmt::Display for FlatTypeDeclarations {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            let mut sep = "";
            for record in &self.records {
                writeln!(f, "{sep}{record}")?;
                sep = "\n";
            }
            for enumeration in &self.enums {
                writeln!(f, "{sep}{enumeration}")?;
                sep = "\n";
            }
            Ok(())
        }
    }

    impl fmt::Display for FlatRecord {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write_lines(
                f,
                format_args!("record {} {{", self.name.as_str()),
                &self.fields,
                "}",
            )
        }
    }

    impl fmt::Display for FlatEnum {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write_lines(
                f,
                format_args!("enum {} {{", self.name.as_str()),
                &self.variants,
                "}",
            )
        }
    }

    impl fmt::Display for FlatVariant {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write_variant(f, self.name.as_str(), &self.fields)
        }
    }

    impl fmt::Display for FlatField {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "{}: {}", self.name.as_str(), self.typ)
        }
    }
}
