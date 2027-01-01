use crate::display::join;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};

use super::printer::Printer;

pub fn data_type_to_string(typ: &FlatDataType) -> String {
    let mut out = String::new();
    write_data_type_to_string(typ, &mut out);
    out
}

pub fn write_data_type_to_string(typ: &FlatDataType, out: &mut String) {
    match typ {
        FlatDataType::String => out.push_str("string"),
        FlatDataType::Bool => out.push_str("boolean"),
        FlatDataType::Int | FlatDataType::Float => out.push_str("number"),
        FlatDataType::Array(inner) => {
            out.push_str("ReadonlyArray<");
            write_data_type_to_string(inner, out);
            out.push('>');
        }
        FlatDataType::Option(inner) => {
            out.push_str("Option<");
            write_data_type_to_string(inner, out);
            out.push('>');
        }
        FlatDataType::Tuple(elements) => {
            out.push_str("Readonly<[");
            for (index, element) in elements.iter().enumerate() {
                if index > 0 {
                    out.push_str(", ");
                }
                write_data_type_to_string(element, out);
            }
            out.push_str("]>");
        }
        FlatDataType::Record(name) | FlatDataType::Enum(name) => {
            out.push_str("T_");
            out.push_str(name.as_str());
        }
        FlatDataType::Function(signature) => {
            let reactive =
                signature.modifier == IrModifier::State || *signature.result == FlatType::Html;
            out.push_str(if reactive { "RenderFn" } else { "Fn" });
            out.push_str("<[");
            for (index, parameter) in signature.parameters.iter().enumerate() {
                if index > 0 {
                    out.push_str(", ");
                }
                write_type_to_string(parameter, reactive, out);
            }
            out.push_str("], ");
            write_type_to_string(&signature.result, reactive, out);
            out.push('>');
        }
    }
}

pub fn type_to_string(typ: &FlatType, reactive: bool) -> String {
    let mut out = String::new();
    write_type_to_string(typ, reactive, &mut out);
    out
}

fn write_type_to_string(typ: &FlatType, reactive: bool, out: &mut String) {
    match (typ, reactive) {
        (FlatType::Data(typ), true) => {
            out.push_str("Tracked<");
            write_data_type_to_string(typ, out);
            out.push('>');
        }
        (FlatType::Data(typ), false) => write_data_type_to_string(typ, out),
        (FlatType::Html, _) => out.push_str("Html"),
    }
}

pub fn write_type_declarations(program: &FlatProgram, out: &mut Printer) {
    for record in &program.types.records {
        let fields: Vec<String> = record
            .fields
            .iter()
            .map(|field| {
                format!(
                    "readonly \"{}\": {}",
                    field.name.as_str(),
                    data_type_to_string(&field.typ)
                )
            })
            .collect();
        let fields = match fields.is_empty() {
            true => "{}".to_string(),
            false => format!("{{ {} }}", fields.join(", ")),
        };
        out.line(format!("/*:: type T_{} = {fields}; */", record.name));
    }
    for enumeration in &program.types.enums {
        let variants = enumeration.variants.iter().map(|variant| {
            let fields = variant.fields.iter().map(|field| {
                format!(
                    ", readonly \"{}\": {}",
                    field.name.as_str(),
                    data_type_to_string(&field.typ)
                )
            });
            format!(
                "{{ readonly _tag: \"{}\"{} }}",
                variant.name,
                fields.collect::<String>()
            )
        });
        let variants = join(variants, " | ").to_string();
        let variants = if variants.is_empty() {
            "empty".to_string()
        } else {
            variants
        };
        out.line(format!("/*:: type T_{} = {variants}; */", enumeration.name));
    }
}
