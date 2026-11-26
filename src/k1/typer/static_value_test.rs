// Copyright (c) 2026 knix
// All rights reserved.

use crate::typer::*;

const BUILTIN_VALUE_COUNT: usize = 4;

#[test]
fn test_basic() {
    let mut system = StaticValuePool::make();

    let s1 = system.add_struct_from_slice(TypeId::from_u32(10).unwrap(), &[]);
    let s2 = system.add_struct_from_slice(TypeId::from_u32(10).unwrap(), &[]);
    assert_eq!(s1, s2);
    assert_eq!(system.pool.len(), BUILTIN_VALUE_COUNT + 1);

    let true1 = system.add(StaticValue::Bool(true));
    let true2 = system.add(StaticValue::Bool(true));
    let false1 = system.add(StaticValue::Bool(false));
    let false2 = system.add(StaticValue::Bool(false));

    assert_eq!(true1, true2);
    assert_eq!(false1, false2);
    assert_ne!(true1, false1);

    let a1 = system.add(StaticValue::Char(b'a'));
    let a2 = system.add(StaticValue::Char(b'a'));
    let b1 = system.add(StaticValue::Char(b'b'));

    assert_eq!(a1, a2);
    assert_ne!(a1, b1);

    let int1 = system.add(StaticValue::Int(TypedIntValue::I32(42)));
    let int2 = system.add(StaticValue::Int(TypedIntValue::I32(42)));
    let int3 = system.add(StaticValue::Int(TypedIntValue::I32(43)));
    let int4 = system.add(StaticValue::Int(TypedIntValue::U32(42)));

    assert_eq!(int1, int2, "Same i32 values should deduplicate");
    assert_ne!(int1, int3, "Different i32 values should be different");
    assert_ne!(int1, int4, "i32(42) and u32(42) should be different types");

    let null1 = system.add(StaticValue::Zero(POINTER_TYPE_ID));
    let null2 = system.add(StaticValue::Zero(POINTER_TYPE_ID));

    assert_eq!(null1, null2);
    assert_eq!(null1, StaticValuePool::NULLPTR);
    assert_eq!(true1, StaticValuePool::TRUE);
    assert_eq!(system.add(StaticValue::Empty(EMPTY_TYPE_ID)), StaticValuePool::EMPTY);
}

#[test]
fn test_float() {
    let mut system = StaticValuePool::make();

    let f1 = system.add(StaticValue::Float(TypedFloatValue::F32(std::f32::consts::PI)));
    let f2 = system.add(StaticValue::Float(TypedFloatValue::F32(std::f32::consts::PI)));
    let f3 = system.add(StaticValue::Float(TypedFloatValue::F64(std::f64::consts::PI)));
    let f4 = system.add(StaticValue::Float(TypedFloatValue::F32(2.71)));

    assert_eq!(f1, f2, "Same f32 values should deduplicate");
    assert_ne!(f1, f3, "f32 and f64 should be different");
    assert_ne!(f1, f4, "Different f32 values should be different");
    assert_eq!(system.pool.len(), BUILTIN_VALUE_COUNT + 3, "Should have 3 unique float values");

    let zero = system.add(StaticValue::Float(TypedFloatValue::F64(0.0)));
    let neg_zero = system.add(StaticValue::Float(TypedFloatValue::F64(-0.0)));
    let nan1 = system.add(StaticValue::Float(TypedFloatValue::F64(f64::NAN)));
    let nan2 = system.add(StaticValue::Float(TypedFloatValue::F64(f64::NAN)));
    assert_ne!(zero, neg_zero, "-0.0 is its own value");
    assert_eq!(nan1, nan2, "NaN with equal bits deduplicates");
}

const TYPE1: TypeId = TypeId::from_u32(1).unwrap();
const TYPE2: TypeId = TypeId::from_u32(2).unwrap();
const TYPE3: TypeId = TypeId::from_u32(3).unwrap();

#[test]
fn test_struct() {
    let mut system = StaticValuePool::make();

    // Create some field values
    let field1 = system.add(StaticValue::Int(TypedIntValue::I32(10)));
    let field2 = system.add(StaticValue::Int(TypedIntValue::I32(20)));
    let field3 = system.add(StaticValue::Int(TypedIntValue::I32(10)));

    let struct1 = system.add_struct_from_slice(TYPE1, &[field1, field2]);

    let struct2 = system.add_struct_from_slice(TYPE1, &[field3, field2]);

    let struct3 = system.add_struct_from_slice(TYPE2, &[field1, field2]);

    assert_eq!(field1, field3, "Same int values should deduplicate first");
    assert_eq!(struct1, struct2, "Structs with same type and equivalent fields should deduplicate");
    assert_ne!(struct1, struct3, "Structs with different types should be different");
}

#[test]
fn test_enum() {
    let mut system = StaticValuePool::make();

    let payload1 = system.add(StaticValue::Int(TypedIntValue::I32(42)));
    let payload2 = system.add(StaticValue::Int(TypedIntValue::I32(42)));

    let enum1 = system.add(StaticValue::Sum(StaticSum {
        sum_type_id: TYPE1,
        variant_index: 0,
        payload: Some(payload1),
    }));

    let enum2 = system.add(StaticValue::Sum(StaticSum {
        sum_type_id: TYPE1,
        variant_index: 0,
        payload: Some(payload2),
    }));

    let enum3 = system.add(StaticValue::Sum(StaticSum {
        sum_type_id: TYPE1,
        variant_index: 1,
        payload: Some(payload1),
    }));

    assert_eq!(payload1, payload2, "Payloads should deduplicate first");
    assert_eq!(enum1, enum2, "Enums with same variant and equivalent payloads should deduplicate");
    assert_ne!(enum1, enum3, "Enums with different variants should be different");
}

#[test]
fn test_span() {
    let mut system = StaticValuePool::make();

    let elem1 = system.add(StaticValue::Int(TypedIntValue::I32(1)));
    let elem2 = system.add(StaticValue::Int(TypedIntValue::I32(2)));
    let elem3 = system.add(StaticValue::Int(TypedIntValue::I32(1)));

    let span1 = add_span(&mut system, TYPE1, &[elem1, elem2]);
    let span2 = add_span(&mut system, TYPE1, &[elem3, elem2]);
    let span3 = add_span(&mut system, TYPE1, &[elem2, elem1]);

    assert_eq!(elem1, elem3, "Elements should deduplicate first");
    assert_eq!(span1, span2, "spans with equivalent elements should deduplicate");
    assert_ne!(span1, span3, "spans with different element order should be different");
}

#[test]
fn test_recurse() {
    let mut system = StaticValuePool::make();

    // Tests recursive deduplication through multiple nesting levels
    let int_val = system.add(StaticValue::Int(TypedIntValue::I32(99)));

    let enum_val = system.add(StaticValue::Sum(StaticSum {
        sum_type_id: TYPE1,
        variant_index: 0,
        payload: Some(int_val),
    }));

    let span_val = add_span(&mut system, TYPE2, &[enum_val, enum_val]);

    let struct_val1 = system.add_struct_from_slice(TYPE3, &[span_val]);

    // Recreate identical nested structure - should deduplicate at every level
    let int_val2 = system.add(StaticValue::Int(TypedIntValue::I32(99)));

    let enum_val2 = system.add(StaticValue::Sum(StaticSum {
        sum_type_id: TYPE1,
        variant_index: 0,
        payload: Some(int_val2),
    }));

    let mem_before = system.mem.bytes_used();
    let span_val2 = add_span(&mut system, TYPE2, &[enum_val2, enum_val2]);

    let struct_val2 = system.add_struct_from_slice(TYPE3, &[span_val2]);

    assert_eq!(int_val, int_val2, "Deep int values should deduplicate");
    assert_eq!(enum_val, enum_val2, "Deep enum values should deduplicate");
    assert_eq!(span_val, span_val2, "Deep span values should deduplicate");
    assert_eq!(struct_val1, struct_val2, "Deep struct values should deduplicate");
    assert_eq!(system.mem.bytes_used(), mem_before, "A dedup hit keeps no storage");

    assert_eq!(system.pool.len(), BUILTIN_VALUE_COUNT + 4);
}

fn add_span(
    system: &mut StaticValuePool,
    type_id: TypeId,
    elements: &[StaticValueId],
) -> StaticValueId {
    system.add_with_storage(|mem| {
        StaticValue::LinearContainer(StaticContainer {
            type_id,
            kind: StaticContainerKind::Span,
            elements: mem.pushn(elements),
        })
    })
}

fn raw_u16_span(system: &mut StaticValuePool, type_id: TypeId, values: &[u16]) -> StaticValueId {
    let mut bytes: Vec<u8> = vec![];
    for v in values {
        bytes.extend_from_slice(&v.to_ne_bytes());
    }
    system.add_with_storage(|mem| {
        StaticValue::RawContainer(StaticRawContainer {
            bytes: mem.push_bytes_aligned(&bytes, 2),
            type_id,
            kind: StaticContainerKind::Span,
            scalar: ScalarType::I16,
        })
    })
}

#[test]
fn test_raw_container() {
    let mut system = StaticValuePool::make();

    let a = raw_u16_span(&mut system, TYPE1, &[1, 2, 3]);
    let b = raw_u16_span(&mut system, TYPE1, &[1, 2, 3]);
    let c = raw_u16_span(&mut system, TYPE1, &[1, 2, 4]);
    let d = raw_u16_span(&mut system, TYPE2, &[1, 2, 3]);
    let empty1 = raw_u16_span(&mut system, TYPE1, &[]);
    let empty2 = raw_u16_span(&mut system, TYPE1, &[]);

    assert_eq!(a, b, "Same bytes and type should deduplicate");
    assert_ne!(a, c, "Different bytes should be different");
    assert_ne!(a, d, "Same bytes under a different container type should be different");
    assert_eq!(empty1, empty2);
    assert_ne!(empty1, a);
    assert_eq!(system.get(a).as_raw_container().unwrap().len(), 3);
    assert_eq!(system.get(empty1).as_raw_container().unwrap().len(), 0);
    assert_eq!(system.pool.len(), BUILTIN_VALUE_COUNT + 4);
}

#[test]
fn test_raw_container_snapshot() {
    let mut system = StaticValuePool::make();
    let a = raw_u16_span(&mut system, TYPE1, &[7, 8, 9]);
    let mut w = crate::snap::SnapWriter::new(crate::snap::InputsHash::ZERO);
    system.snap(&mut w);
    let bytes = w.finish();

    let mut restored = StaticValuePool::make();
    let mut r = crate::snap::SnapReader::new(&bytes, crate::snap::InputsHash::ZERO).unwrap();
    restored.restore(&mut r);
    assert_eq!(restored.get(a).as_raw_container().unwrap().len(), 3);
    let again = raw_u16_span(&mut restored, TYPE1, &[7, 8, 9]);
    assert_eq!(again, a, "Re-adding the same bytes after restore should hit the restored id");
}
