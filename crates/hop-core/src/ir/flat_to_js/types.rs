use crate::display::join;
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_type::{FlatDataType, FlatType};
use crate::ir::ir_binder::IrBinder;

use super::analysis::is_reactive;
use super::printer::Printer;

pub fn data(typ: &FlatDataType) -> String {
    match typ {
        FlatDataType::String => "string".to_string(),
        FlatDataType::Bool => "boolean".to_string(),
        FlatDataType::Int | FlatDataType::Float => "number".to_string(),
        FlatDataType::Array(inner) => format!("ReadonlyArray<{}>", data(inner)),
        FlatDataType::Option(inner) => format!("Option<{}>", data(inner)),
        FlatDataType::Tuple(elements) => {
            format!("Readonly<[{}]>", join(elements.iter().map(data), ", "))
        }
        FlatDataType::Record(name) | FlatDataType::Enum(name) => format!("T_{name}"),
        FlatDataType::Function(signature) => {
            let reactive = is_reactive(signature.modifier, &signature.result);
            let parameters = (signature.parameters.iter()).map(|p| value(p, reactive));
            format!(
                "{}<[{}], {}>",
                if reactive { "RenderFn" } else { "Fn" },
                join(parameters, ", "),
                value(&signature.result, reactive)
            )
        }
    }
}

pub fn value(typ: &FlatType, reactive: bool) -> String {
    match (typ, reactive) {
        (FlatType::Data(typ), true) => format!("Tracked<{}>", data(typ)),
        (FlatType::Data(typ), false) => data(typ),
        (FlatType::Html, true) => "Html".to_string(),
        (FlatType::Html, false) => "Html | null".to_string(),
    }
}

pub fn captures(captures: &[IrBinder<FlatType>]) -> String {
    let captures = captures.iter().map(|capture| match &capture.typ {
        FlatType::Data(typ) => data(typ),
        FlatType::Html => unreachable!("a lambda captures no Html"),
    });
    format!("[{}]", join(captures, ", "))
}

pub fn write_declarations(program: &FlatProgram, out: &mut Printer) {
    for record in &program.types.records {
        let fields: Vec<String> = (record.fields.iter())
            .map(|field| format!("readonly \"{}\": {}", field.name.as_str(), data(&field.typ)))
            .collect();
        let fields = match fields.is_empty() {
            true => "{}".to_string(),
            false => format!("{{ {} }}", fields.join(", ")),
        };
        out.line(format!("/*:: type T_{} = {fields}; */", record.name));
    }
    for enumeration in &program.types.enums {
        let variants = enumeration.variants.iter().map(|variant| {
            let fields = (variant.fields.iter()).map(|field| {
                format!(
                    ", readonly \"{}\": {}",
                    field.name.as_str(),
                    data(&field.typ)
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
