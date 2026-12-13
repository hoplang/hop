use super::bounded_vec::BoundedVec;
use super::value::Value;
use crate::ir::flat_type::FlatDataType;
use crate::ir::flat_type_declarations::{FlatField, FlatTypeDeclarations, FlatVariant};
use crate::symbols::type_name::TypeName;
use rand::{Rng, RngExt};
use std::rc::Rc;

/// Recursion depth at which generation stops making random choices and
/// steers toward the shortest terminating value instead.
const MAX_DEPTH: usize = 8;

#[derive(Clone, Copy)]
pub enum LeafValues {
    Placeholders,
    #[cfg(test)]
    EdgeCases,
}

fn random_word(rng: &mut impl Rng) -> Value<'static> {
    const WORDS: &[&str] = &["foo", "bar", "baz"];
    Value::String(WORDS[rng.random_range(0..WORDS.len())].into())
}

#[cfg(test)]
fn random_edge_string(rng: &mut impl Rng) -> Value<'static> {
    const PIECES: &[&str] = &[
        "foo",
        " ",
        "<",
        ">",
        "&",
        "\"",
        "'",
        "\\",
        "\u{8}",
        "\u{c}",
        "\r",
        "\n",
        "\t",
        "\u{1}",
        "é",
        "😀",
        "</script>",
        "javascript:",
    ];
    let text: String = (0..rng.random_range(0..=3))
        .map(|_| PIECES[rng.random_range(0..PIECES.len())])
        .collect();
    Value::String(text.into())
}

#[cfg(test)]
fn random_edge_int(rng: &mut impl Rng) -> Value<'static> {
    const INTS: &[i32] = &[0, 1, -1, 100, i32::MIN, i32::MAX];
    match rng.random_bool(0.5) {
        true => Value::Int(INTS[rng.random_range(0..INTS.len())]),
        false => Value::Int(rng.random()),
    }
}

#[cfg(test)]
fn random_edge_float(rng: &mut impl Rng) -> Value<'static> {
    const FLOATS: &[f64] = &[
        0.0,
        -0.0,
        0.1,
        -1.5,
        100.0,
        123.0,
        1e20,
        1e21,
        0.000123,
        1e-6,
        1e-7,
        5e-324,
        f64::MIN_POSITIVE,
        f64::MAX,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NAN,
    ];
    match rng.random_bool(0.5) {
        true => Value::Float(FLOATS[rng.random_range(0..FLOATS.len())]),
        false => Value::Float(f64::from_bits(rng.random())),
    }
}

/// Whether a value of the given type can be constructed without expanding
/// any named type in `visiting`. Restores `visiting` before returning.
fn can_construct(
    ty: &FlatDataType,
    types: &FlatTypeDeclarations,
    visiting: &mut Vec<TypeName>,
) -> bool {
    if let Some(name) = named(ty) {
        if visiting.contains(name) {
            return false;
        }
        visiting.push(name.clone());
    }
    let ok = match ty {
        FlatDataType::String
        | FlatDataType::Bool
        | FlatDataType::Int
        | FlatDataType::Float
        // Arrays and options can always terminate as empty and None
        | FlatDataType::Array(_)
        | FlatDataType::Option(_) => true,
        FlatDataType::Tuple(elements) => elements
            .iter()
            .all(|element| can_construct(element, types, visiting)),
        FlatDataType::Record(name) => record_fields(types, name)
            .iter()
            .all(|field| can_construct(&field.typ, types, visiting)),
        FlatDataType::Enum(name) => enum_variants(types, name).iter().any(|v| {
            v.fields
                .iter()
                .all(|field| can_construct(&field.typ, types, visiting))
        }),
        FlatDataType::Function(_) => false,
    };
    if named(ty).is_some() {
        visiting.pop();
    }
    ok
}

fn named(ty: &FlatDataType) -> Option<&TypeName> {
    match ty {
        FlatDataType::Record(name) | FlatDataType::Enum(name) => Some(name),
        _ => None,
    }
}

fn record_fields<'a>(types: &'a FlatTypeDeclarations, name: &TypeName) -> &'a [FlatField] {
    &types.record(name).expect("record must be declared").fields
}

fn enum_variants<'a>(types: &'a FlatTypeDeclarations, name: &TypeName) -> &'a [FlatVariant] {
    &types
        .enumeration(name)
        .expect("enum must be declared")
        .variants
}

///
/// Recursively generates values for nested types (arrays, options, records, enums).
///
/// Recursive types are supported. Beyond a fixed depth, options become None,
/// arrays become empty and enums only pick variants that can finish without
/// re-entering a type already being expanded.
///
/// Panics if the type has no finite values at all, e.g. a record whose
pub fn random_value(
    rng: &mut impl Rng,
    ty: &FlatDataType,
    types: &FlatTypeDeclarations,
    leaves: LeafValues,
) -> Value<'static> {
    random_value_at_depth(rng, ty, types, leaves, 0, &mut Vec::new())
}

fn random_value_at_depth(
    rng: &mut impl Rng,
    ty: &FlatDataType,
    types: &FlatTypeDeclarations,
    leaves: LeafValues,
    depth: usize,
    visiting: &mut Vec<TypeName>,
) -> Value<'static> {
    if depth == MAX_DEPTH && !can_construct(ty, types, &mut Vec::new()) {
        panic!("cannot generate a value for infinitely recursive type {ty:?}");
    }
    if depth >= MAX_DEPTH
        && let Some(name) = named(ty)
    {
        visiting.push(name.clone());
    }
    let value = generate(rng, ty, types, leaves, depth, visiting);
    if depth >= MAX_DEPTH && named(ty).is_some() {
        visiting.pop();
    }
    value
}

fn generate(
    rng: &mut impl Rng,
    ty: &FlatDataType,
    types: &FlatTypeDeclarations,
    leaves: LeafValues,
    depth: usize,
    visiting: &mut Vec<TypeName>,
) -> Value<'static> {
    match ty {
        FlatDataType::String => match leaves {
            LeafValues::Placeholders => random_word(rng),
            #[cfg(test)]
            LeafValues::EdgeCases => random_edge_string(rng),
        },
        FlatDataType::Bool => Value::Bool(rng.random_bool(0.5)),
        FlatDataType::Int => match leaves {
            LeafValues::Placeholders => Value::Int(rng.random_range(0..=100)),
            #[cfg(test)]
            LeafValues::EdgeCases => random_edge_int(rng),
        },
        FlatDataType::Float => match leaves {
            LeafValues::Placeholders => Value::Float(rng.random_range(0.0..100.0)),
            #[cfg(test)]
            LeafValues::EdgeCases => random_edge_float(rng),
        },
        FlatDataType::Array(inner) => {
            let len = if depth >= MAX_DEPTH {
                0
            } else {
                rng.random_range(0..=5)
            };
            let elements = (0..len)
                .map(|_| random_value_at_depth(rng, inner, types, leaves, depth + 1, visiting));
            Value::Array(Rc::new(
                BoundedVec::new(elements).expect("the length is within the limit"),
            ))
        }
        FlatDataType::Option(inner) => {
            if depth < MAX_DEPTH && rng.random_bool(0.5) {
                Value::Option(Some(Rc::new(random_value_at_depth(
                    rng,
                    inner,
                    types,
                    leaves,
                    depth + 1,
                    visiting,
                ))))
            } else {
                Value::Option(None)
            }
        }
        FlatDataType::Tuple(elements) => Value::Tuple(
            elements
                .iter()
                .map(|element| {
                    random_value_at_depth(rng, element, types, leaves, depth + 1, visiting)
                })
                .collect(),
        ),
        FlatDataType::Record(name) => {
            let map = record_fields(types, name)
                .iter()
                .map(|field| {
                    (
                        field.name.clone(),
                        random_value_at_depth(rng, &field.typ, types, leaves, depth + 1, visiting),
                    )
                })
                .collect();
            Value::Record(map)
        }
        FlatDataType::Enum(name) => {
            let variants = enum_variants(types, name);
            let variant = if depth >= MAX_DEPTH {
                // Nonempty since the type passed can_construct when it
                // crossed MAX_DEPTH or was chosen by an enclosing filter
                let candidates: Vec<&FlatVariant> = variants
                    .iter()
                    .filter(|v| {
                        v.fields
                            .iter()
                            .all(|field| can_construct(&field.typ, types, visiting))
                    })
                    .collect();
                candidates[rng.random_range(0..candidates.len())]
            } else {
                &variants[rng.random_range(0..variants.len())]
            };
            let fields = variant
                .fields
                .iter()
                .map(|field| {
                    (
                        field.name.clone(),
                        random_value_at_depth(rng, &field.typ, types, leaves, depth + 1, visiting),
                    )
                })
                .collect();
            Value::Enum(variant.name.clone(), fields)
        }
        FlatDataType::Function(_) => panic!("cannot generate a closure"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hop::typing::Ty;
    use crate::ir::flat_type_declarations_builder::FlatTypeDeclarationsBuilder;
    use rand::SeedableRng;
    use rand::rngs::SmallRng;

    #[test]
    fn recursive_enum_generation_terminates() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Tree",
                [
                    (
                        "Node",
                        vec![
                            ("left", Ty::named("Tree")),
                            ("middle", Ty::named("Tree")),
                            ("right", Ty::named("Tree")),
                        ],
                    ),
                    ("Leaf", vec![]),
                ],
            )
            .build();
        let ty = FlatDataType::Enum(TypeName::parse("Tree").unwrap());
        for seed in 0..50 {
            let mut rng = SmallRng::seed_from_u64(seed);
            random_value(&mut rng, &ty, &types, LeafValues::Placeholders);
        }
    }

    #[test]
    fn recursive_record_through_option_terminates() {
        let types = FlatTypeDeclarationsBuilder::new()
            .record(
                "Node",
                [("value", Ty::Int), ("next", Ty::option(Ty::named("Node")))],
            )
            .build();
        let ty = FlatDataType::Record(TypeName::parse("Node").unwrap());
        for seed in 0..50 {
            let mut rng = SmallRng::seed_from_u64(seed);
            random_value(&mut rng, &ty, &types, LeafValues::Placeholders);
        }
    }

    #[test]
    fn mutually_recursive_enums_terminate() {
        let types = FlatTypeDeclarationsBuilder::new()
            .enum_(
                "Expr",
                [
                    ("Lit", vec![("value", Ty::Int)]),
                    ("Group", vec![("items", Ty::named("ExprList"))]),
                ],
            )
            .enum_(
                "ExprList",
                [
                    (
                        "Cons",
                        vec![("head", Ty::named("Expr")), ("tail", Ty::named("ExprList"))],
                    ),
                    ("Nil", vec![]),
                ],
            )
            .build();
        let ty = FlatDataType::Enum(TypeName::parse("Expr").unwrap());
        for seed in 0..50 {
            let mut rng = SmallRng::seed_from_u64(seed);
            random_value(&mut rng, &ty, &types, LeafValues::Placeholders);
        }
    }

    #[test]
    #[should_panic(expected = "cannot generate a value")]
    fn uninhabited_recursive_record_panics() {
        let types = FlatTypeDeclarationsBuilder::new()
            .record("Node", [("value", Ty::Int), ("next", Ty::named("Node"))])
            .build();
        let ty = FlatDataType::Record(TypeName::parse("Node").unwrap());
        let mut rng = SmallRng::seed_from_u64(0);
        random_value(&mut rng, &ty, &types, LeafValues::Placeholders);
    }

    #[test]
    fn array_length_defaults_to_zero_through_five() {
        let ty = FlatDataType::Array(Box::new(FlatDataType::Int));
        let types = FlatTypeDeclarations::default();
        for seed in 0..50 {
            let mut rng = SmallRng::seed_from_u64(seed);
            let value = random_value(&mut rng, &ty, &types, LeafValues::Placeholders);
            let Value::Array(items) = value else {
                panic!("expected Value::Array");
            };
            assert!(items.len() <= 5);
        }
    }
}
