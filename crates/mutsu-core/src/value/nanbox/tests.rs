//! NaN-box invariants: size/niche, exhaustive lossless round-trips, pointer
//! identity, refcount neutrality (Arc + Gc header bookkeeping), encoding edge
//! cases. These are the step-B ground truth BEFORE the representation flip
//! wires `NanBox` into `Value` — run under Miri to validate the raw-pointer
//! round-trips (`cargo miri test value::nanbox`).

use super::*;
use crate::env::Env;
use crate::value::ValueMap;

fn roundtrip(repr: ValueRepr) -> ValueRepr {
    NanBox::from_repr(repr).into_repr()
}

/// Debug output is the equality proxy: `ValueRepr` has no `PartialEq`, and
/// `Debug` prints through to every payload (Gc/Arc Debug delegate to the
/// pointee), so equal output means an equal decoded structure.
fn assert_roundtrip(repr: ValueRepr) {
    let expect = format!("{repr:?}");
    let got = format!("{:?}", roundtrip(repr));
    assert_eq!(got, expect);
}

#[test]
fn word_is_8_bytes_with_a_niche() {
    assert_eq!(std::mem::size_of::<NanBox>(), 8);
    assert_eq!(std::mem::size_of::<Option<NanBox>>(), 8);
}

#[test]
fn kind_tags_roundtrip_exhaustively() {
    for k in 0..KIND_COUNT {
        let kind = kind_from_u8(k);
        let word = word_for_kind(kind, 0);
        match classify(word.get()) {
            Classified::Kind(back) => assert_eq!(back, kind, "kind {k} corrupted"),
            _ => panic!("kind {k} classified as Int/Num"),
        }
    }
}

#[test]
fn small_ints_inline_and_big_ints_box_losslessly() {
    for v in [
        0,
        1,
        -1,
        42,
        SMALL_INT_MIN,
        SMALL_INT_MAX,
        SMALL_INT_MIN - 1,
        SMALL_INT_MAX + 1,
        i64::MIN,
        i64::MAX,
    ] {
        match roundtrip(ValueRepr::Int(v)) {
            ValueRepr::Int(back) => assert_eq!(back, v),
            other => panic!("Int({v}) decoded as {other:?}"),
        }
    }
    // Inline vs boxed split is where the design says it is.
    let inline = NanBox::from_repr(ValueRepr::Int(SMALL_INT_MAX));
    assert_eq!(inline.bits() >> TAG_SHIFT, INT_PAGE);
    let boxed = NanBox::from_repr(ValueRepr::Int(SMALL_INT_MAX + 1));
    assert!(boxed.bits() >> TAG_SHIFT >= KIND_PAGE_BASE);
}

#[test]
fn nums_roundtrip_bit_exactly_and_nan_canonicalizes() {
    for f in [
        0.0,
        -0.0,
        1.5,
        -1.5,
        std::f64::consts::PI,
        1e300,
        -1e300,
        f64::MIN_POSITIVE,
        5e-324, // subnormal
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::MAX,
        f64::MIN,
    ] {
        match roundtrip(ValueRepr::Num(f)) {
            ValueRepr::Num(back) => {
                assert_eq!(back.to_bits(), f.to_bits(), "bits changed for {f}")
            }
            other => panic!("Num({f}) decoded as {other:?}"),
        }
    }
    // Every NaN (sign/payload included) collapses to a NaN.
    for nan_bits in [
        CANONICAL_NAN,
        0x7FF8_0000_0000_0001,
        0xFFF8_0000_0000_0000,
        0xFFFF_FFFF_FFFF_FFFF,
        0x7FF0_0000_0000_0001, // signaling
    ] {
        match roundtrip(ValueRepr::Num(f64::from_bits(nan_bits))) {
            ValueRepr::Num(back) => assert!(back.is_nan()),
            other => panic!("NaN decoded as {other:?}"),
        }
    }
}

#[test]
fn str_pointer_identity_and_refcounts_survive() {
    let s = Arc::new(crate::value::StrBody::from("shared".to_string()));
    assert_eq!(Arc::strong_count(&s), 1);
    let b = NanBox::from_repr(ValueRepr::Str(s.clone()));
    assert_eq!(Arc::strong_count(&s), 2, "the word owns one reference");
    let b2 = b.clone();
    assert_eq!(Arc::strong_count(&s), 3, "clone bumps");
    drop(b2);
    assert_eq!(Arc::strong_count(&s), 2, "drop releases");
    match b.into_repr() {
        ValueRepr::Str(back) => {
            assert!(Arc::ptr_eq(&back, &s), "identity preserved");
        }
        other => panic!("decoded as {other:?}"),
    }
    // `into_repr` consumed the word's reference and `back` dropped with the
    // match arm — only the local `s` remains.
    assert_eq!(Arc::strong_count(&s), 1);
}

#[test]
fn gc_container_identity_and_header_bookkeeping_survive() {
    let data = Gc::new(ArrayData {
        items: vec![Value::int(1), Value::int(2)],
        ..Default::default()
    });
    assert_eq!(data.strong_count(), 1);
    let b = NanBox::from_repr(ValueRepr::Array(data.clone(), ArrayKind::Array));
    assert_eq!(
        data.strong_count(),
        2,
        "the word owns one GC-visible handle"
    );
    let b2 = b.clone();
    assert_eq!(
        data.strong_count(),
        3,
        "NanBox::clone goes through Gc::clone"
    );
    drop(b2);
    assert_eq!(data.strong_count(), 2, "NanBox::drop goes through Gc::drop");
    match b.into_repr() {
        ValueRepr::Array(back, kind) => {
            assert_eq!(kind, ArrayKind::Array);
            assert!(Gc::ptr_eq(&back, &data), "container identity preserved");
            assert_eq!(back.items.len(), 2);
        }
        other => panic!("decoded as {other:?}"),
    }
    assert_eq!(data.strong_count(), 1, "all transferred handles released");
}

#[test]
fn array_kind_and_container_flags_travel_in_the_tag() {
    for kind in [
        ArrayKind::List,
        ArrayKind::Array,
        ArrayKind::ItemList,
        ArrayKind::ItemArray,
        ArrayKind::Shaped,
        ArrayKind::ItemShaped,
        ArrayKind::Lazy,
    ] {
        match roundtrip(ValueRepr::Array(Gc::new(ArrayData::default()), kind)) {
            ValueRepr::Array(_, back) => assert_eq!(back, kind),
            other => panic!("decoded as {other:?}"),
        }
    }
    for itemized in [false, true] {
        match roundtrip(ValueRepr::Hash(Gc::new(HashData::default()), itemized)) {
            ValueRepr::Hash(_, back) => assert_eq!(back, itemized),
            other => panic!("decoded as {other:?}"),
        }
    }
    for mutable in [false, true] {
        match roundtrip(ValueRepr::Set(
            Gc::new(SetData {
                elements: HashSet::new(),
                original_keys: None,
                value_type: None,
                key_type: None,
                declared_type: None,
                which_id: Default::default(),
            }),
            mutable,
        )) {
            ValueRepr::Set(_, back) => assert_eq!(back, mutable),
            other => panic!("decoded as {other:?}"),
        }
    }
}

#[test]
fn container_ref_cell_identity_survives() {
    let cell = Gc::new(crate::value::ContainerCell::new(Value::int(7)));
    for flavor in [
        ContainerRefFlavor::Plain,
        ContainerRefFlavor::SharedItemized,
        ContainerRefFlavor::BoundItemized,
        ContainerRefFlavor::BoundDecont,
    ] {
        match roundtrip(ValueRepr::ContainerRef(cell.clone(), flavor)) {
            ValueRepr::ContainerRef(back, back_flavor) => {
                assert_eq!(back_flavor, flavor);
                assert!(Gc::ptr_eq(&back, &cell), ":= binding identity preserved");
                *back.lock().unwrap() = Value::int(9);
            }
            other => panic!("decoded as {other:?}"),
        }
    }
    assert_eq!(cell.lock().unwrap().as_int(), Some(9));
}

#[test]
fn container_ref_itemization_is_holder_local() {
    let cell = Gc::new(crate::value::ContainerCell::new(Value::int(7)));
    let plain = Value::container_ref(cell.clone());
    let itemized = Value::container_ref_itemized(cell);

    assert!(plain.is_container_ref());
    assert!(itemized.is_container_ref());
    assert!(!plain.container_ref_is_itemized());
    assert!(itemized.container_ref_is_itemized());
    assert!(plain.same_variant(&itemized));
    assert!(matches!(plain.view(), ValueView::ContainerRef(_)));
    assert!(matches!(itemized.view(), ValueView::ContainerRef(_)));
}

#[test]
fn container_ref_itemized_roundtrips_as_the_same_value_repr_variant() {
    let cell = Gc::new(crate::value::ContainerCell::new(Value::int(3)));
    match roundtrip(ValueRepr::ContainerRef(
        cell.clone(),
        ContainerRefFlavor::SharedItemized,
    )) {
        ValueRepr::ContainerRef(back, itemized) => {
            assert_eq!(itemized, ContainerRefFlavor::SharedItemized);
            assert!(Gc::ptr_eq(&back, &cell), ":= binding identity preserved");
        }
        other => panic!("decoded as {other:?}"),
    }
}

fn sample_sub() -> Gc<SubData> {
    Gc::new(SubData {
        fixtures: None,
        package: crate::sym!("Main"),
        name: crate::sym!("nanbox-test-sub"),
        params: crate::value::empty_params(),
        param_defs: crate::value::empty_param_defs(),
        body: std::sync::Arc::new(vec![]),
        is_rw: false,
        is_raw: false,
        env: Env::new(),
        assumed_positional: vec![],
        assumed_named: ValueMap::default(),
        id: 12345,
        is_direct_code: false,
        is_rebuilt: false,
        loop_label: None,
        empty_sig: false,
        is_bare_block: false,
        compiled_code: None,
        compiled_fns: None,
        compiled_routine: None,
        is_decl_expr_thunk: false,
        source_line: None,
        source_file: None,
        owned_captures: vec![],
        authoritative_captures: vec![],
        own_cell_captures: vec![],
        upvalues: vec![],
        captured_fatal_mode: false,
        param_name_syms_cache: std::sync::OnceLock::new(),
        _state_scope_guard: None,
        captured_readonly: None,
        routine_cell: Default::default(),
        routine_ctx: Default::default(),
    })
}

#[test]
fn weak_sub_stays_weak_and_expires() {
    let sub = sample_sub();
    let weak = Gc::downgrade(&sub);
    let b = NanBox::from_repr(ValueRepr::WeakSub(weak));
    assert_eq!(
        sub.strong_count(),
        1,
        "a weak payload adds no strong handle"
    );
    let b2 = b.clone();
    match b2.into_repr() {
        ValueRepr::WeakSub(w) => {
            let up = w.upgrade().expect("still alive");
            assert!(Gc::ptr_eq(&up, &sub));
        }
        other => panic!("decoded as {other:?}"),
    }
    drop(sub);
    match b.into_repr() {
        ValueRepr::WeakSub(w) => assert!(w.upgrade().is_none(), "expired after drop"),
        other => panic!("decoded as {other:?}"),
    }
}

#[test]
fn instance_reads_class_and_id_back_from_the_pointee() {
    let class = crate::sym!("NanboxTestClass");
    let mut attrs = AttrMap::new();
    attrs.insert("x".to_string(), Value::int(1));
    // queue_destroy=false: keep the DESTROY registry out of a unit test.
    let node = Gc::new(InstanceAttrs::new(class, attrs, 777, false));
    match roundtrip(ValueRepr::Instance {
        class_name: class,
        attributes: node.clone(),
        id: 777,
    }) {
        ValueRepr::Instance {
            class_name,
            attributes,
            id,
        } => {
            assert_eq!(class_name, class);
            assert_eq!(id, 777);
            assert!(Gc::ptr_eq(&attributes, &node));
        }
        other => panic!("decoded as {other:?}"),
    }
}

#[test]
fn shared_multifield_box_decodes_by_clone_unique_by_move() {
    // Unique word: decode moves the payload (no clone) — observable via the
    // inner Arc's count staying 1 through the round-trip.
    let inner = Arc::new(Value::int(5));
    let b = NanBox::from_repr(ValueRepr::GenericRange {
        start: inner.clone(),
        end: Arc::new(Value::int(9)),
        written: None,
        excl_start: false,
        excl_end: true,
    });
    assert_eq!(Arc::strong_count(&inner), 2);
    match b.into_repr() {
        ValueRepr::GenericRange {
            start,
            excl_start,
            excl_end,
            ..
        } => {
            assert!(Arc::ptr_eq(&start, &inner), "field identity preserved");
            assert!(!excl_start);
            assert!(excl_end);
        }
        other => panic!("decoded as {other:?}"),
    }
    // Shared word: both clones decode to the same field pointers.
    let b = NanBox::from_repr(ValueRepr::Mixin(
        inner.clone(),
        crate::gc::Gc::new(ValueMap::default().into()),
    ));
    let b2 = b.clone();
    let (r1, r2) = (b.into_repr(), b2.into_repr());
    match (r1, r2) {
        (ValueRepr::Mixin(a1, _), ValueRepr::Mixin(a2, _)) => {
            assert!(Arc::ptr_eq(&a1, &a2), "shared box decodes to shared fields");
            assert!(Arc::ptr_eq(&a1, &inner));
        }
        other => panic!("decoded as {other:?}"),
    }
}

/// One sample per variant (several for the variants with flavours).
pub(super) fn every_variant_samples() -> Vec<ValueRepr> {
    vec![
        ValueRepr::Int(42),
        ValueRepr::Int(i64::MIN),
        ValueRepr::BigInt(Arc::new(NumBigInt::from(10).pow(30))),
        ValueRepr::Num(2.5),
        ValueRepr::Str(Arc::new(crate::value::StrBody::from("hello".to_string()))),
        ValueRepr::Bool(true),
        ValueRepr::Bool(false),
        ValueRepr::Range(1, 10),
        ValueRepr::RangeExcl(-3, 7),
        ValueRepr::RangeExclStart(0, 5),
        ValueRepr::RangeExclBoth(i64::MIN, i64::MAX),
        ValueRepr::GenericRange {
            start: Arc::new(Value::str("a".to_string())),
            end: Arc::new(Value::str("z".to_string())),
            written: Some(Box::new((Value::int(1), Value::int(2)))),
            excl_start: true,
            excl_end: false,
        },
        ValueRepr::Array(
            Gc::new(ArrayData {
                items: vec![Value::int(1), Value::str("two".to_string())],
                value_type: Some("Int".to_string()),
                default: Some(Box::new(Value::int(0))),
                ..Default::default()
            }),
            ArrayKind::List,
        ),
        ValueRepr::Hash(
            Gc::new(HashData {
                map: ValueMap::from_iter([("k".to_string(), Value::int(1))]),
                ..Default::default()
            }),
            false,
        ),
        ValueRepr::Rat(3, 4),
        ValueRepr::FatRat(-7, 2),
        ValueRepr::BigRat(
            Box::new(NumBigInt::from(10).pow(25)),
            Box::new(NumBigInt::from(3)),
            false,
        ),
        ValueRepr::BigRat(
            Box::new(NumBigInt::from(10).pow(25)),
            Box::new(NumBigInt::from(7)),
            true,
        ),
        ValueRepr::Complex(1.5, -2.5),
        ValueRepr::Set(
            Gc::new(SetData {
                elements: HashSet::from(["a".to_string()]),
                original_keys: None,
                value_type: None,
                key_type: None,
                declared_type: Some("SetHash".to_string()),
                which_id: Default::default(),
            }),
            true,
        ),
        ValueRepr::Bag(
            Gc::new(BagData {
                counts: HashMap::from([("b".to_string(), NumBigInt::from(2))]),
                original_keys: None,
                value_type: None,
                key_type: None,
                declared_type: None,
                which_id: Default::default(),
            }),
            false,
        ),
        ValueRepr::Mix(
            Gc::new(MixData {
                weights: HashMap::from([("m".to_string(), crate::value::MixWeight::Num(0.5))]),
                original_keys: None,
                value_type: None,
                key_type: None,
                declared_type: None,
                which_id: Default::default(),
            }),
            true,
        ),
        ValueRepr::Package(crate::sym!("Foo::Bar")),
        ValueRepr::Routine {
            package: crate::sym!("Main"),
            name: crate::sym!("frobnicate"),
            is_regex: true,
            captured_regex: None,
        },
        ValueRepr::Pair(Gc::new(PairData {
            key: PairKey::String("key".to_string()),
            value: Value::int(9),
            source: None,
            which_id: Default::default(),
        })),
        ValueRepr::ValuePair(Gc::new(PairData {
            key: PairKey::Value(Value::int(1)),
            value: Value::str("v".to_string()),
            source: None,
            which_id: Default::default(),
        })),
        ValueRepr::Enum {
            enum_type: crate::sym!("Color"),
            key: crate::sym!("Red"),
            value: EnumValue::Int(0),
            index: 0,
        },
        ValueRepr::Regex(Arc::new("\\d+".to_string())),
        ValueRepr::RegexWithAdverbs(Box::new(RegexAdverbs {
            pattern: Arc::new("a.b".to_string()),
            global: true,
            exhaustive: false,
            overlap: false,
            repeat: Some(Value::int(2)),
            nth: None,
            pos: false,
            pos_value: None,
            continue_: false,
            continue_value: None,
            ignore_case: true,
            sigspace: false,
            samecase: false,
            samespace: false,
            source_adverbs: None,
            display_pattern: None,
            captured: None,
            topic: None,
            source_tree: None,
            id: Default::default(),
            name: Default::default(),
        })),
        ValueRepr::RegexCaptured(Arc::new(crate::value::RegexClosure {
            pattern: Arc::new("a { $x }".to_string()),
            scope: Some(Arc::new(
                [("x".to_string(), Value::int(3))]
                    .into_iter()
                    .collect::<ValueMap>(),
            )),
            source_tree: None,
            signature: None,
            topic: None,
            declared_source: None,
            id: Default::default(),
            name: Default::default(),
        })),
        ValueRepr::Sub(sample_sub()),
        ValueRepr::Junction {
            kind: JunctionKind::Any,
            values: Arc::new(vec![Value::int(1), Value::int(2)]),
        },
        ValueRepr::Junction {
            kind: JunctionKind::None,
            values: Arc::new(vec![]),
        },
        ValueRepr::Seq(crate::value::SeqBody::reified(vec![Value::int(1)])),
        ValueRepr::HyperSeq(crate::value::SeqBody::reified(vec![Value::int(2)])),
        ValueRepr::RaceSeq(crate::value::SeqBody::reified(vec![Value::int(3)])),
        ValueRepr::Slip(Arc::new(vec![Value::int(4)]), false),
        ValueRepr::Slip(Arc::new(vec![Value::int(4)]), true),
        ValueRepr::SlipShared(
            crate::gc::Gc::new(crate::value::SlipNode::new(crate::gc::Gc::new(
                crate::value::ArrayData::new(vec![Value::int(5)]),
            ))),
            false,
        ),
        ValueRepr::SlipShared(
            crate::gc::Gc::new(crate::value::SlipNode::new(crate::gc::Gc::new(
                crate::value::ArrayData::new(vec![Value::int(5)]),
            ))),
            true,
        ),
        ValueRepr::Version {
            parts: vec![
                VersionPart::Num(1),
                VersionPart::Str("beta".to_string()),
                VersionPart::Whatever,
            ],
            plus: true,
            minus: false,
            text: Some("01.beta.*".into()),
        },
        ValueRepr::Nil,
        ValueRepr::Whatever,
        ValueRepr::HyperWhatever,
        ValueRepr::Mixin(
            Arc::new(Value::int(1)),
            crate::gc::Gc::new(
                ValueMap::from_iter([("Bool".to_string(), Value::truth(true))]).into(),
            ),
        ),
        ValueRepr::Capture {
            positional: Box::new(vec![Value::int(1)]),
            named: Box::new(ValueMap::from_iter([("n".to_string(), Value::int(2))])),
        },
        ValueRepr::Uni(crate::gc::Gc::new(UniData::new(
            "NFC".to_string(),
            vec![97, 98, 99],
        ))),
        ValueRepr::RakuAst(Arc::new(crate::rakuast::RakuAstNode {
            origin: Default::default(),
            class: crate::rakuast::RakuAstClass::IntLiteral,
            fields: vec![crate::rakuast::RakuAstField {
                name: None,
                value: crate::rakuast::RakuAstFieldValue::Node(crate::rakuast::Item::int(42)),
            }],
        })),
        ValueRepr::Proxy {
            fetcher: Box::new(Value::NIL),
            storer: Box::new(Value::NIL),
            subclass: Some((
                crate::sym!("MyProxy"),
                crate::value::proxy_subclass_attrs(crate::sym!("MyProxy"), AttrMap::new()),
            )),
            decontainerized: true,
            var_object: false,
        },
        ValueRepr::ParametricRole {
            base_name: crate::sym!("R1"),
            type_args: vec![Value::str("C1".to_string())],
        },
        ValueRepr::CustomType(Box::new(CustomTypeData {
            how: Box::new(Value::NIL),
            repr: "P6opaque".to_string(),
            name: crate::sym!("CustomT"),
            id: 1,
        })),
        ValueRepr::CustomTypeInstance(Box::new(CustomTypeInstanceData {
            type_id: 1,
            how: Box::new(Value::NIL),
            repr: "P6opaque".to_string(),
            type_name: crate::sym!("CustomT"),
            attributes: Arc::new(ValueMap::default()),
            id: 2,
        })),
        ValueRepr::Scalar(Box::new(Value::int(11))),
        ValueRepr::ContainerRef(
            Gc::new(crate::value::ContainerCell::new(Value::int(3))),
            ContainerRefFlavor::Plain,
        ),
        ValueRepr::LazyThunk(Arc::new(LazyThunkData {
            thunk: Value::NIL,
            cache: Mutex::new(Some(Value::int(5))),
        })),
        ValueRepr::HashEntryRef {
            root: crate::value::EntryRoot::Hash(Gc::new(HashData::default())),
            path: vec![
                crate::value::EntryStep::Key("a".to_string()),
                crate::value::EntryStep::Index(1),
            ],
            eager: false,
        },
    ]
}

/// One sample per remaining variant, Debug-compared through the round-trip.
#[test]
fn every_variant_roundtrips_losslessly() {
    for repr in every_variant_samples() {
        assert_roundtrip(repr);
    }
}

#[test]
fn lazy_list_roundtrips_by_identity() {
    // `LazyList` has interior Mutex state and no meaningful Debug shape, so
    // check node identity instead of Debug equality.
    let node = Gc::new(LazyList {
        fixtures: None,
        origin: None,
        env: Env::new(),
        cache: Mutex::new(Some(vec![Value::int(1)])),
        generation_state: Mutex::new(None),
        compiled_code: None,
        compiled_fns: None,
        elems_count: None,
        scan_spec: None,
        sequence_spec: None,
        coroutine: None,
        lazy_pipe: None,
        closure_seq: None,
        walk_pending: None,
        cat_pull: None,
        list_context: false,
        hyper_kind: Default::default(),
        hyper_config: None,
        cached_no_sink: false,
        generator_origin: None,
        exhausted: Default::default(),
        producer: Default::default(),
        iterator_use: Default::default(),
        itemized: false,
    });
    match roundtrip(ValueRepr::LazyList(node.clone())) {
        ValueRepr::LazyList(back) => assert!(Gc::ptr_eq(&back, &node)),
        other => panic!("decoded as {other:?}"),
    }
    assert_eq!(node.strong_count(), 1);
}

#[test]
fn promise_and_channel_roundtrip_sharing_state() {
    let p = SharedPromise::new();
    let b = NanBox::from_repr(ValueRepr::Promise(p.clone()));
    match b.into_repr() {
        ValueRepr::Promise(back) => {
            back.keep(Value::int(42), String::new(), String::new());
            assert_eq!(p.status(), "Kept", "decoded promise shares state");
        }
        other => panic!("decoded as {other:?}"),
    }

    let c = SharedChannel::new();
    let b = NanBox::from_repr(ValueRepr::Channel(c.clone()));
    match b.into_repr() {
        ValueRepr::Channel(back) => {
            back.send(Value::int(7));
            assert_eq!(
                c.receive_result().ok().flatten().and_then(|v| v.as_int()),
                Some(7)
            );
        }
        other => panic!("decoded as {other:?}"),
    }
}

#[test]
fn debug_matches_the_repr_debug() {
    let b = NanBox::from_repr(ValueRepr::Pair(Gc::new(PairData {
        key: PairKey::String("k".to_string()),
        value: Value::int(1),
        source: None,
        which_id: Default::default(),
    })));
    assert_eq!(
        format!("{b:?}"),
        format!(
            "{:?}",
            ValueRepr::Pair(Gc::new(PairData {
                key: PairKey::String("k".to_string()),
                value: Value::int(1),
                source: None,
                which_id: Default::default(),
            }))
        )
    );
}

/// `Clone`/`Drop` skip [`payload_op`] entirely for a payload-free kind (see
/// [`kind_owns_payload`]). Pin both directions of that classification.
///
/// The listing side is guaranteed by construction -- `payload_free_kinds!` is
/// expanded both as `payload_op`'s do-nothing arm and as
/// `kind_owns_payload`'s test -- but "the macro lists the right kinds" is not,
/// so check each listed kind really does round-trip through a clone and a drop
/// unchanged.
#[test]
fn payload_free_kinds_survive_clone_and_drop_without_payload_op() {
    let payload_free = [
        ValueRepr::Nil,
        ValueRepr::Whatever,
        ValueRepr::HyperWhatever,
        ValueRepr::Bool(true),
        ValueRepr::Bool(false),
        ValueRepr::Package(crate::sym!("Int")),
    ];
    for repr in payload_free {
        let expect = format!("{repr:?}");
        let word = NanBox::from_repr(repr);
        match classify(word.0.get()) {
            Classified::Kind(kind) => assert!(
                !kind_owns_payload(kind),
                "{kind:?} is missing from payload_free_kinds!()"
            ),
            other => panic!(
                "{expect} classified as {:?}",
                std::mem::discriminant(&other)
            ),
        }
        // A clone and a drop of the clone must leave the original intact --
        // exactly what the skipped `payload_op` would have guaranteed.
        drop(word.clone());
        assert_eq!(format!("{:?}", word.into_repr()), expect);
    }
}

/// The other direction: a refcounted word must never be classified
/// payload-free, or its clone would not bump and its drop would not release.
#[test]
fn refcounted_kinds_are_never_payload_free() {
    let s = Arc::new(crate::value::StrBody::from("shared".to_string()));
    let word = NanBox::from_repr(ValueRepr::Str(s.clone()));
    match classify(word.0.get()) {
        Classified::Kind(kind) => assert!(kind_owns_payload(kind), "Str must own its payload"),
        other => panic!("Str classified as {:?}", std::mem::discriminant(&other)),
    }
    let dup = word.clone();
    assert_eq!(Arc::strong_count(&s), 3, "clone still bumps");
    drop(dup);
    assert_eq!(Arc::strong_count(&s), 2, "drop still releases");
    drop(word);
    assert_eq!(Arc::strong_count(&s), 1);
}

#[test]
fn from_int_matches_the_generic_encode_at_every_boundary() {
    for v in [
        0,
        1,
        -1,
        SMALL_INT_MAX,
        SMALL_INT_MIN,
        SMALL_INT_MAX + 1,
        SMALL_INT_MIN - 1,
        i64::MAX,
        i64::MIN,
    ] {
        let fast = NanBox::from_int(v).into_repr();
        let generic = NanBox::from_repr(ValueRepr::Int(v)).into_repr();
        assert!(
            matches!((&fast, &generic), (ValueRepr::Int(a), ValueRepr::Int(b)) if *a == v && *b == v),
            "{v}: {fast:?} vs {generic:?}"
        );
    }
}

#[test]
fn element_store_shape_agrees_with_the_view() {
    use crate::value::ElementStoreShape;
    let cell = Gc::new(crate::value::ContainerCell::new(Value::int(1)));
    let cases: Vec<(Value, ElementStoreShape)> = vec![
        (Value::int(5), ElementStoreShape::Plain),
        (Value::num(1.5), ElementStoreShape::Plain),
        (Value::str_from("x"), ElementStoreShape::Plain),
        (Value::NIL, ElementStoreShape::Plain),
        (
            Value::from_repr(ValueRepr::ContainerRef(
                cell.clone(),
                crate::value::ContainerRefFlavor::Plain,
            )),
            ElementStoreShape::Container,
        ),
        (
            Value::from_repr(ValueRepr::Scalar(Box::new(Value::int(1)))),
            ElementStoreShape::Container,
        ),
        (
            Value::pair("k".to_string(), Value::int(1)),
            ElementStoreShape::Pair,
        ),
    ];
    for (value, shape) in cases {
        assert_eq!(value.element_store_shape(), shape, "{value:?}");
    }
}
