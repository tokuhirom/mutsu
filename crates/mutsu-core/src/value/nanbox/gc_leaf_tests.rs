//! `NanBox::is_gc_leaf`: exactly the words `Value::gc_trace` yields nothing
//! for may skip it.

use crate::value::Value;

fn yielded(v: &Value) -> usize {
    let mut n = 0;
    v.gc_trace(&mut |_| n += 1);
    n
}

#[test]
fn plain_data_is_a_leaf() {
    let leaves = [
        Value::str("word".to_string()),
        Value::str("x".repeat(100)),
        Value::int(7),
        Value::int(i64::MAX),
        Value::bigint(num_bigint::BigInt::from(10).pow(30)),
        Value::num(1.5),
        crate::value::make_rat(1, 3),
    ];
    for v in &leaves {
        assert!(v.0.is_gc_leaf(), "{v:?} should be a leaf");
        assert_eq!(yielded(v), 0);
    }
}

#[test]
fn values_with_edges_are_not_leaves() {
    let arr = Value::array(vec![Value::str("a".to_string())]);
    let pair = Value::pair("k".to_string(), arr.clone());
    for v in [&arr, &pair] {
        assert!(!v.0.is_gc_leaf(), "{v:?} must be traced");
        assert_eq!(yielded(v), 1);
    }
}
