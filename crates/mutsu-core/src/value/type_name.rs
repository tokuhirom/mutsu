//! The Raku type name of a built-in value (`.^name` of the non-instance
//! variants). A pure function of the value's shape, so it lives with `Value`
//! rather than in the runtime (issue #10779); `runtime::utils` re-exports it.

use super::{Value, ValueView};

pub fn value_type_name(value: &Value) -> &'static str {
    // A lazy `Match` names its class from its capture node: `view()` would
    // materialize it, and the name is the same either way.
    if value.is_lazy_match_value() {
        return value.match_dispatch_class();
    }
    // The common scalars answer from the tag, without the `view()` decode
    // (the same names as their arms below).
    if value.as_int().is_some() {
        return "Int";
    }
    if value.is_str_value() {
        return "Str";
    }
    if value.as_num().is_some() {
        return "Num";
    }
    if value.as_bool().is_some() {
        return "Bool";
    }
    // An `IterationBuffer` is a view of a list's storage node (ADR-12700),
    // never the `List` its `ValueView` decodes as.
    if value.is_iteration_buffer_view() {
        return "IterationBuffer";
    }
    // A plain instance answers from its tag (its arm below), without the
    // general view (ADR-22594).
    if value.plain_instance_class().is_some() {
        return "Any";
    }
    // A code value answers through the typed peek (its arm below).
    if let Some(data) = value.as_sub() {
        return sub_type_name(data);
    }
    if let Some((_, kind)) = value.as_array() {
        return if kind.is_real_array() {
            "Array"
        } else {
            "List"
        };
    }
    match value.view() {
        // A `VarRef` is a transient binder wrapper, not a type: report the type
        // of the variable's value.
        ValueView::VarRef { value, .. } => value_type_name(value),
        // `Buf`/`Blob` element storage never surfaces as a Raku-level value:
        // it lives in the buffer instance's attribute cell and only
        // `value::value_buf` reads it. Answer as the buffer it backs.
        ValueView::BufStorage(_) => "Buf",
        ValueView::RakuAst(node) => node.class.printed_name(),
        ValueView::Int(_) => "Int",
        ValueView::BigInt(_) => "Int",
        ValueView::Num(_) => "Num",
        ValueView::Str(_) => "Str",
        ValueView::Bool(_) => "Bool",
        ValueView::Array(_, kind) if kind.is_real_array() => "Array",
        ValueView::Array(_, _) => "List",
        // A `gather` block and finite closure sequence evaluate to a `Seq` in
        // Raku; other lazy lists (`lazy for`, arithmetic/closure sequences)
        // present as `Array`/`List`.
        // `.List`/`.Array`/`.cache` on a lazy Seq changes the reported type
        // without forcing reification, so honour those context markers first.
        ValueView::LazyList(ll) if ll.hyper_kind() == crate::value::HyperKind::Hyper => "HyperSeq",
        ValueView::LazyList(ll) if ll.hyper_kind() == crate::value::HyperKind::Race => "RaceSeq",
        ValueView::LazyList(ll) if ll.in_list_context() => "List",
        // CatHandle iterators pull from the live handle on demand internally,
        // but Rakudo exposes both `.lines` and `.handles` as eager `Seq`s.
        ValueView::LazyList(ll) if ll.is_cat_pull() => "Seq",
        ValueView::LazyList(ll) if ll.walk_pending.is_some() => "Seq",
        ValueView::LazyList(ll) if ll.is_from_gather() => "Seq",
        ValueView::LazyList(ll) if ll.has_finite_closure_endpoint() => "Seq",
        // An untagged genuinely-lazy list (an infinite arithmetic/closure
        // sequence, `1…∞`, that was never assigned into an `@` slot or given
        // an explicit `.List`/`.Array` context) is a bare `Seq` in Raku —
        // measured: `(1…∞).^name` is `Seq`. Only a context-tagged or
        // non-lazy `LazyList` defaults to `Array` below.
        ValueView::LazyList(ll) if ll.is_genuinely_lazy() => "Seq",
        ValueView::LazyList(_) => "Array",
        ValueView::Hash(ref h) if h.declared_type.as_deref() == Some("Map") => "Map",
        // A pseudo-package view of a lexical pad (`MY::`, `OUTER::`,
        // `LEXICAL::`, `DYNAMIC::`) is a `PseudoStash` in raku, not a `Hash`.
        // mutsu keeps the pad snapshot as a hash and carries the type as its
        // declared type, the same way `Map` is carried.
        ValueView::Hash(ref h) if h.declared_type.as_deref() == Some("PseudoStash") => {
            "PseudoStash"
        }
        // `%?RESOURCES` is a `Distribution::Resources` in raku; mutsu keeps the
        // resource map as a hash and carries the type as its declared type.
        ValueView::Hash(ref h) if h.declared_type.as_deref() == Some("Distribution::Resources") => {
            "Distribution::Resources"
        }
        // The lexical pad of a unit (`CompUnit::Handle.unit`, `nqp::ctxlexpad`)
        // is an MVMContext lexpad in raku, not a `Hash`: `nqp::iterator`,
        // `existskey` and `atkey` take it. mutsu keeps the pad as a hash and
        // carries the type as its declared type.
        ValueView::Hash(ref h) if h.declared_type.as_deref() == Some("BOOTContext") => {
            "BOOTContext"
        }
        ValueView::Hash(_) => "Hash",
        ValueView::Range(_, _)
        | ValueView::RangeExcl(_, _)
        | ValueView::RangeExclStart(_, _)
        | ValueView::RangeExclBoth(_, _)
        | ValueView::GenericRange { .. } => "Range",
        ValueView::Pair(_, _) | ValueView::ValuePair(_, _) => "Pair",
        ValueView::Rat(_, _) => "Rat",
        ValueView::FatRat(_, _) => "FatRat",
        ValueView::BigRat(_, _) => {
            if value.is_bigfatrat() {
                "FatRat"
            } else {
                "Rat"
            }
        }
        ValueView::Complex(_, _) => "Complex",
        ValueView::Set(_, is_mutable) => {
            if is_mutable {
                "SetHash"
            } else {
                "Set"
            }
        }
        ValueView::Bag(_, is_mutable) => {
            if is_mutable {
                "BagHash"
            } else {
                "Bag"
            }
        }
        ValueView::Mix(_, is_mutable) => {
            if is_mutable {
                "MixHash"
            } else {
                "Mix"
            }
        }
        ValueView::Nil => "Nil",
        ValueView::Sub(data) => sub_type_name(&data),
        ValueView::WeakSub(data) => data
            .upgrade()
            .map_or("Sub", |data| routine_type_name(data.name)),
        // A builtin routine handle is a `Sub` (Rakudo: `&say.^name` is "Sub"),
        // except a builtin-method lookup handle (`"abc".^lookup("uc")`), whose
        // package is the owning type, which is a `Method`. "Routine" itself is
        // never a concrete value's type in Rakudo.
        ValueView::Routine {
            is_regex,
            package,
            name,
            ..
        } => {
            if is_regex {
                "Regex"
            } else if crate::qualified::is_global_package(package) {
                routine_type_name(name)
            } else {
                "Method"
            }
        }
        ValueView::Package(_) => "Package",
        ValueView::Enum { .. } => "Int",
        ValueView::Instance { .. } => "Any",
        ValueView::Junction { .. } => "Junction",
        ValueView::Regex(_) | ValueView::RegexWithAdverbs { .. } => "Regex",
        ValueView::Version { .. } => "Version",
        // `.cache`/`.List` on a Seq whose source is not yet reified return a
        // second handle over the same body tagged `SeqView::List` (ADR-0038
        // phase 3) rather than forcing — read that tag here so `.^name`
        // agrees with `type_matches_value` without pulling anything.
        ValueView::Seq(body) => match body.view() {
            crate::value::SeqView::List | crate::value::SeqView::ItemList => "List",
            crate::value::SeqView::Seq | crate::value::SeqView::ItemSeq => "Seq",
        },
        ValueView::HyperSeq(_) => "HyperSeq",
        ValueView::RaceSeq(_) => "RaceSeq",
        ValueView::Slip(_) => "Slip",
        ValueView::Promise(_) => "Promise",
        ValueView::Channel(_) => "Channel",
        ValueView::Whatever => "Whatever",
        ValueView::HyperWhatever => "HyperWhatever",
        ValueView::Capture { .. } => "Capture",
        ValueView::Uni(u) => match &*u.form {
            "NFC" => "NFC",
            "NFD" => "NFD",
            "NFKC" => "NFKC",
            "NFKD" => "NFKD",
            _ => "Uni",
        },
        ValueView::Mixin(inner, mixins) => {
            if mixins.contains_key("Str") {
                match inner.view() {
                    ValueView::Int(_) | ValueView::BigInt(_) => "IntStr",
                    ValueView::Num(_) => "NumStr",
                    ValueView::Rat(_, _) | ValueView::FatRat(_, _) | ValueView::BigRat(_, _) => {
                        "RatStr"
                    }
                    ValueView::Complex(_, _) => "ComplexStr",
                    _ => value_type_name(inner),
                }
            } else {
                value_type_name(inner)
            }
        }
        // A Proxy subclass (`class P is Proxy`, a native positional
        // reference's `IntPosRef`) is named after the subclass.
        ValueView::Proxy {
            subclass: Some((name, _)),
            ..
        } => name.as_str(),
        ValueView::Proxy { .. } => "Proxy",
        ValueView::ParametricRole { .. } => "Package",
        ValueView::CustomType { .. } => "CustomType",
        ValueView::CustomTypeInstance(_) => "CustomTypeInstance",
        ValueView::Scalar(inner) => value_type_name(inner),
        ValueView::LazyThunk(thunk_data) => {
            let cache = thunk_data.cache.lock().unwrap();
            if let Some(ref cached) = *cache {
                // Leak the type name since we need a 'static str
                // This is fine because type names are a small finite set
                return value_type_name(cached);
            }
            "Scalar"
        }
        ValueView::HashEntryRef { .. } => value_type_name(&value.hash_entry_read()),
        ValueView::ContainerRef(_) => value.with_deref(value_type_name),
        ValueView::ContainerView(cell) => crate::value::container_view_class(&cell),
    }
}

/// The type's debug name in MoarVM's unboxing refusal, `This type cannot
/// unbox to a native string: P6opaque, NAME`: a class instance, a type
/// object and an enum value name their own type, and a value with a role
/// mixed in is `Int+{R} mixin` (#21018). Every other value names its
/// built-in type as [`value_type_name`] does.
// Cost: O(n), n = length of the type name.
pub fn unbox_debug_name(value: &Value) -> std::borrow::Cow<'static, str> {
    let name = match value.view() {
        ValueView::Instance { .. } | ValueView::Enum { .. } | ValueView::Mixin(..) => {
            super::types::what_type_name(value)
        }
        ValueView::Package(_) => return super::types::what_type_name(value).into(),
        _ => return value_type_name(value).into(),
    };
    // A role mixed into a value, or onto an instance's class (`P.new but R`
    // is an instance of the generated class `P+{R}`), is a mixin type.
    if name.contains("+{") {
        format!("{name} mixin").into()
    } else {
        name.into()
    }
}

/// The class of a sub named `name`: `Operator` for an operator's name,
/// `Sub` for any other.
// Cost: O(1), a per-symbol memo; O(n) once per symbol, n = name length.
pub fn routine_type_name(name: crate::symbol::Symbol) -> &'static str {
    static OPERATORS: crate::symbol::SymbolMemo = crate::symbol::SymbolMemo::new();
    let is_operator = |name: &str| u16::from(!crate::op_prec::routine_category(name).is_empty());
    if OPERATORS.get(name, is_operator) == 1 {
        "Operator"
    } else {
        "Sub"
    }
}

/// The `Sub` arm of [`value_type_name`]: the kind its env records, else
/// `Block` for a bare block and `Sub` for the rest.
fn sub_type_name(data: &super::SubData) -> &'static str {
    match data
        .env
        .get_sym(crate::symbol::well_known::callable_type())
        .and_then(Value::as_str)
    {
        Some("Method") => "Method",
        Some("Submethod") => "Submethod",
        Some("WhateverCode") => "WhateverCode",
        Some("Block") => "Block",
        _ => {
            if data.is_bare_block {
                "Block"
            } else {
                routine_type_name(data.name)
            }
        }
    }
}
