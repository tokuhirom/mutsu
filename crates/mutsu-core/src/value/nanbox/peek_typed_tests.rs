//! The typed peeks (`peek_typed.rs`) answer exactly what the matching
//! `view()` arm would: same kinds, same payload. Checked over one sample of
//! every variant plus every flavour the peeks distinguish by tag.

use super::tests::every_variant_samples;
use super::*;

fn samples() -> Vec<Value> {
    let mut out: Vec<Value> = every_variant_samples()
        .into_iter()
        .map(|repr| Value(NanBox::from_repr(repr)))
        .collect();
    for kind in [
        ArrayKind::List,
        ArrayKind::Array,
        ArrayKind::ItemList,
        ArrayKind::ItemArray,
        ArrayKind::Shaped,
        ArrayKind::ItemShaped,
        ArrayKind::Lazy,
    ] {
        out.push(Value::array_with_kind(
            Gc::new(ArrayData::new(vec![Value::int(1)])),
            kind,
        ));
    }
    out.push(Value::vm_array(vec![Value::int(2)]));
    out.push(Value::iteration_buffer_view(Gc::new(ArrayData::new(
        vec![],
    ))));
    out.push(Value::vm_hash(HashData::default()));
    out.push(Value::hash(ValueMap::default()).with_hash_itemized(true));
    let cell = || Gc::new(crate::value::ContainerCell::new(Value::int(3)));
    out.push(Value::container_ref(cell()));
    out.push(Value::container_ref_itemized(cell()));
    out.push(Value::container_ref_bound_itemized(cell()));
    out.push(Value::container_view(cell()));
    out.push(Value::make_instance(
        crate::sym!("Point"),
        std::collections::HashMap::new(),
    ));
    out.push(Value::NIL);
    out.push(Value::int(i64::MAX));
    out
}

#[test]
fn typed_peeks_agree_with_view() {
    for v in samples() {
        let what = format!("{v:?}");
        let view = v.view();
        assert_eq!(
            matches!(view, ValueView::ContainerRef(_)),
            v.as_container_ref().is_some(),
            "as_container_ref: {what}"
        );
        if let (ValueView::ContainerRef(a), Some(b)) = (&view, v.as_container_ref()) {
            assert!(Gc::ptr_eq(a, &b), "{what}");
        }
        assert_eq!(
            matches!(view, ValueView::ContainerView(_)),
            v.as_container_view().is_some(),
            "as_container_view: {what}"
        );
        if let (ValueView::ContainerView(a), Some(b)) = (&view, v.as_container_view()) {
            assert!(Gc::ptr_eq(a, &b), "{what}");
        }
        assert_eq!(
            matches!(view, ValueView::Array(..)),
            v.as_array().is_some(),
            "as_array: {what}"
        );
        if let (ValueView::Array(a, ka), Some((b, kb))) = (&view, v.as_array()) {
            assert!(Gc::ptr_eq(a, &b) && *ka == kb, "{what}");
        }
        assert_eq!(
            matches!(view, ValueView::Array(..)),
            v.as_array_data().is_some(),
            "as_array_data: {what}"
        );
        assert_eq!(
            matches!(view, ValueView::Instance { .. }),
            v.as_instance().is_some(),
            "as_instance: {what}"
        );
        if let (ValueView::Instance { class_name, id, .. }, Some(p)) = (&view, v.as_instance()) {
            assert!(*class_name == p.class_name && *id == p.id, "{what}");
        }
        let plain_class = match &view {
            ValueView::Instance { class_name, .. } if !v.is_lazy_match_value() => Some(*class_name),
            _ => None,
        };
        assert_eq!(plain_class, v.plain_instance_class(), "{what}");
        let package = match &view {
            ValueView::Package(sym) => Some(*sym),
            _ => None,
        };
        assert_eq!(package, v.package_symbol(), "package_symbol: {what}");
        assert_eq!(
            matches!(view, ValueView::Hash(_)),
            v.is_hash_view(),
            "is_hash_view: {what}"
        );
        assert_eq!(
            matches!(view, ValueView::Promise(_)),
            v.is_promise_value(),
            "is_promise_value: {what}"
        );
        let scalar = match &view {
            ValueView::Int(_) | ValueView::BigInt(_) => Some("Int"),
            ValueView::Num(_) => Some("Num"),
            ValueView::Str(_) => Some("Str"),
            ValueView::Bool(_) => Some("Bool"),
            ValueView::Rat(..) => Some("Rat"),
            ValueView::FatRat(..) => Some("FatRat"),
            ValueView::BigRat(..) if v.is_bigfatrat() => Some("FatRat"),
            ValueView::BigRat(..) => Some("Rat"),
            ValueView::Complex(..) => Some("Complex"),
            _ => None,
        };
        assert_eq!(
            scalar,
            v.builtin_scalar_type().map(|s| s.as_str()),
            "builtin_scalar_type: {what}"
        );
        assert_eq!(
            scalar.is_some(),
            v.is_builtin_scalar(),
            "is_builtin_scalar: {what}"
        );
    }
}

/// ADR-22594 D1: each kind-set probe answers exactly what matching the view
/// would.
#[test]
fn kind_set_probes_agree_with_view() {
    for v in samples() {
        let what = format!("{v:?}");
        let n = &v.0;
        let view = v.view();
        let range = matches!(
            view,
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
        );
        assert_eq!(range, n.is_range_view(), "is_range_view: {what}");
        assert_eq!(
            matches!(view, ValueView::Array(..)),
            n.is_array_view(),
            "is_array_view: {what}"
        );
        assert_eq!(
            matches!(
                view,
                ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            ),
            n.is_associative_view(),
            "is_associative_view: {what}"
        );
        assert_eq!(
            matches!(view, ValueView::Instance { .. }),
            n.is_instance_view(),
            "is_instance_view: {what}"
        );
        for m in [false, true] {
            assert_eq!(
                matches!(view, ValueView::Set(_, x) if x == m),
                n.is_set_kind(m),
                "is_set_kind({m}): {what}"
            );
            assert_eq!(
                matches!(view, ValueView::Bag(_, x) if x == m),
                n.is_bag_kind(m),
                "is_bag_kind({m}): {what}"
            );
            assert_eq!(
                matches!(view, ValueView::Mix(_, x) if x == m),
                n.is_mix_kind(m),
                "is_mix_kind({m}): {what}"
            );
        }
        assert_eq!(
            matches!(view, ValueView::Capture { .. }),
            n.is_capture(),
            "is_capture: {what}"
        );
        assert_eq!(
            matches!(
                view,
                ValueView::Rat(..) | ValueView::FatRat(..) | ValueView::BigRat(..)
            ),
            n.is_rational_view(),
            "is_rational_view: {what}"
        );
        assert_eq!(
            matches!(view, ValueView::Hash(_)),
            v.is_hash_view_value(),
            "is_hash_view_value: {what}"
        );
    }
}

#[test]
fn hash_and_pair_peeks_agree_with_view() {
    let mut values = samples();
    values.push(Value::pair("k".to_string(), Value::int(1)));
    values.push(Value::value_pair(
        Value::str("s".to_string()),
        Value::int(2),
    ));
    values.push(Value::value_pair(Value::int(3), Value::int(4)));
    for v in values {
        let what = format!("{v:?}");
        let view = v.view();
        assert_eq!(
            matches!(view, ValueView::Hash(_)),
            v.as_hash().is_some(),
            "as_hash: {what}"
        );
        if let (ValueView::Hash(a), Some(b)) = (&view, v.as_hash()) {
            assert!(Gc::ptr_eq(a, &b), "{what}");
        }
        match (&view, v.as_string_pair()) {
            (ValueView::Pair(k, val), Some((pk, pv))) => {
                assert_eq!(*k, pk, "{what}");
                assert!(std::ptr::eq(*val, pv), "{what}");
            }
            (ValueView::Pair(..), None) | (_, Some(_)) => {
                panic!("as_string_pair disagrees with view: {what}")
            }
            _ => {}
        }
    }
}
