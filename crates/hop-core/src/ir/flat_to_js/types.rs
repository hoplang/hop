use crate::display::join;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_type::{FlatDataType, FlatType, IrModifier};

use super::printer::Printer;

pub fn data_type_to_string(typ: &FlatDataType) -> String {
    match typ {
        FlatDataType::String => "string".to_string(),
        FlatDataType::Bool => "boolean".to_string(),
        FlatDataType::Int | FlatDataType::Float => "number".to_string(),
        FlatDataType::Array(inner) => format!("ReadonlyArray<{}>", data_type_to_string(inner)),
        FlatDataType::Option(inner) => format!("Option<{}>", data_type_to_string(inner)),
        FlatDataType::Tuple(elements) => {
            format!(
                "Readonly<[{}]>",
                join(elements.iter().map(data_type_to_string), ", ")
            )
        }
        FlatDataType::Record(name) | FlatDataType::Enum(name) => format!("T_{name}"),
        FlatDataType::Function(signature) => {
            let reactive =
                signature.modifier == IrModifier::State || *signature.result == FlatType::Html;
            let parameters = signature
                .parameters
                .iter()
                .map(|p| type_to_string(p, reactive));
            format!(
                "{}<[{}], {}>",
                if reactive { "RenderFn" } else { "Fn" },
                join(parameters, ", "),
                type_to_string(&signature.result, reactive)
            )
        }
    }
}

pub fn type_to_string(typ: &FlatType, reactive: bool) -> String {
    match (typ, reactive) {
        (FlatType::Data(typ), true) => format!("Tracked<{}>", data_type_to_string(typ)),
        (FlatType::Data(typ), false) => data_type_to_string(typ),
        (FlatType::Html, _) => "Html".to_string(),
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
