//! Value identity: `===` (`values_identical`), `nqp::eqaddr`
//! (`values_same_object`) and container-preserving identity. Pure functions of
//! the values, so they live in `value` (#10779); `runtime::utils` re-exports them.

use crate::value::which_key::value_which_key;
use crate::value::{Value, ValueView};

/// `nqp::eqaddr`: are these the same object? Unlike `===`
/// ([`values_identical`]), this never consults `.WHICH`: two instances of a
/// class with a constant user `WHICH` are `===` but not the same object, and
/// two separately built strings with equal text are not the same object
/// either (both measured against rakudo). `eqaddr` used to share `===`'s
/// helper, whose user-`WHICH` memo made its answer depend on whether a `===`
/// had run on the pair first.
///
/// Values mutsu stores unboxed (small integers, nums, rationals) have no
/// identity of their own and compare by value, as MoarVM's cached small
/// integers do.
/// The name a type object's identity is keyed by: the pun class of a role
/// with defaulted parameters is registered as `Box\0default[Any]`, but it is
/// the very type `Box.^pun` answers, so both key as `Box` (#17206). The
/// composed name of a `but`-mixed type object (`Box\0default[Any]+{Marker}`)
/// loses the same segment, so `T.WHICH` and `T.make(1).WHAT.WHICH` agree.
// Cost: O(n), n = length of the name.
pub fn type_identity_name(name: &str) -> std::borrow::Cow<'_, str> {
    const MARK: &str = "\u{0}default[";
    let Some(start) = name.find(MARK) else {
        return std::borrow::Cow::Borrowed(name);
    };
    let mut depth = 0usize;
    for (i, c) in name[start + MARK.len() - 1..].char_indices() {
        match c {
            '[' => depth += 1,
            ']' => {
                depth -= 1;
                if depth == 0 {
                    let end = start + MARK.len() - 1 + i + 1;
                    let rest = type_identity_name(&name[end..]);
                    return std::borrow::Cow::Owned(format!("{}{}", &name[..start], rest));
                }
            }
            _ => {}
        }
    }
    std::borrow::Cow::Borrowed(name)
}

// Cost: O(1).
pub fn values_same_object(left: &Value, right: &Value) -> bool {
    // A raw `VMArray`/`VMHash` and the `List`/`Hash` `nqp::hllize` made from
    // it share their storage node but are different objects (ADR-12666).
    if let Some(same) = left.same_collection_object(right) {
        return same;
    }
    match (left.view(), right.view()) {
        (ValueView::Instance { id: a, .. }, ValueView::Instance { id: b, .. }) => a == b,
        (ValueView::Instance { .. }, _) | (_, ValueView::Instance { .. }) => false,
        (ValueView::Str(a), ValueView::Str(b)) => std::sync::Arc::ptr_eq(&a, &b),
        // A Junction is an object of its own: `=:=` does not thread over it.
        (ValueView::Junction { .. }, _) | (_, ValueView::Junction { .. }) => {
            left.nanbox_bits() == right.nanbox_bits()
        }
        _ => values_identical(left, right),
    }
}

/// Whether two code values stand for one code object.
// Cost: O(1).
pub(super) fn same_code_object(a: &crate::value::SubData, b: &crate::value::SubData) -> bool {
    // One object can be several values: each carries the id of the registration
    // (one per run of `my sub f`) or clone it stands for.
    if std::ptr::eq(a, b) || a.id == b.id {
        return true;
    }
    // A value built from the declaration alone does not know which one it is:
    // the same package and name count as the same routine
    // (`&foo === &EXPORT::ALL::foo`).
    (a.is_rebuilt || b.is_rebuilt)
        && a.name == b.name
        && a.package == b.package
        && a.name.with_str(|name| !name.is_empty())
        // `&CORE::abs` beside the program's own `sub abs`.
        && is_core_routine(a) == is_core_routine(b)
}

/// Whether `sub` is the setting's routine taken while the program declares one
/// of its name (`Interpreter::core_routine_sub`).
// Cost: O(1) hashed probe.
fn is_core_routine(sub: &crate::value::SubData) -> bool {
    sub.env.contains_key(crate::meta_ns::CORE_ROUTINE_KEY)
}

pub fn values_identical(left: &Value, right: &Value) -> bool {
    // The same word is the same value: one pointer, or one inline payload
    // (`NaN === NaN` is True in Raku too).
    if left.nanbox_bits() == right.nanbox_bits() {
        return true;
    }
    match (left.view(), right.view()) {
        // `.WHICH` is the identity of the value, not of the container holding
        // it: an array element read through its aliasing cell (a `.sort`
        // leaves `@b`'s slots as `ContainerRef`s) is still the same List.
        // Without this the pair fell through to the structural `eqv` arm, so
        // two distinct but equal Lists tested `∈` each other (Game::Entities'
        // t/sorting.t).
        //
        // A cell that holds the very word it is compared with is settled
        // first, without cloning either value.
        (ValueView::ContainerRef(_), _)
            if !right.is_container_ref()
                && left.with_deref(|l| l.nanbox_bits() == right.nanbox_bits()) =>
        {
            true
        }
        (ValueView::Scalar(_) | ValueView::ContainerRef(_), _)
        | (_, ValueView::Scalar(_) | ValueView::ContainerRef(_)) => values_identical(
            &left.descalarize().deref_container(),
            &right.descalarize().deref_container(),
        ),
        // A view of an Array/Hash node `does` composed roles onto is that
        // node: the variable holds the plain node, `does` answers the view
        // (ADR-20967 §3.2, #21224).
        (ValueView::Mixin(inner, _), ValueView::Array(..) | ValueView::Hash(_))
            if matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(_)) =>
        {
            values_identical(inner, right)
        }
        (ValueView::Array(..) | ValueView::Hash(_), ValueView::Mixin(inner, _))
            if matches!(inner.view(), ValueView::Array(..) | ValueView::Hash(_)) =>
        {
            values_identical(left, inner)
        }
        // Two pairs are the same when their keys and their values are.
        (ValueView::Pair(ak, av), ValueView::Pair(bk, bv)) => ak == bk && values_identical(av, bv),
        (ValueView::ValuePair(ak, av), ValueView::ValuePair(bk, bv)) => {
            values_identical(ak, bk) && values_identical(av, bv)
        }
        (ValueView::Pair(k, a), ValueView::ValuePair(key, b))
        | (ValueView::ValuePair(key, b), ValueView::Pair(k, a)) => {
            matches!(key.descalarize().deref_container().view(), ValueView::Str(text) if text.as_str() == k.as_str())
                && values_identical(a, b)
        }
        // The same name is the same type object.
        (ValueView::Package(a), ValueView::Package(b)) => a == b,
        // A `but`-mixed type object (`Box.^pun but Marker`) is the composed
        // class its instances' `.WHAT` answers (#17206).
        (ValueView::Mixin(inner, mixins), ValueView::Package(name))
        | (ValueView::Package(name), ValueView::Mixin(inner, mixins))
            if matches!(inner.view(), ValueView::Package(_))
                && crate::value::role_mixin_suffix(mixins).is_some() =>
        {
            // Only a composed class (`Box\0default[Any]+{Marker}`) is the
            // mixin's type; a bare name is the role/class it was made from.
            // Decided first: the common comparison is against `Nil`/`Any`
            // (an absence test), where rendering the mixin's own name -- its
            // base type's name and the `+{...}` suffix -- is wasted.
            let other = name.resolve();
            if !other.contains("+{") {
                return false;
            }
            let composed = if left.is_mixin_value() {
                crate::value::types::what_type_name(left)
            } else {
                crate::value::types::what_type_name(right)
            };
            // The composed name is the user-facing one, so a class whose role
            // is a lexical `my role` (registered under its ADR-0047 mangled
            // storage name, `R\0<decl-id>`) is compared by its user-facing
            // name too: upstream NativeCall's `CArray.^mixin(TypedCArray[T])`
            // composes such a role.
            let other = if other.contains('\u{0}') {
                crate::value::user_facing_type_name(&other).into_owned()
            } else {
                other
            };
            type_identity_name(&composed) == type_identity_name(&other)
        }
        // A parameterized role type object is one type per distinct argument
        // list (`R[Str, Int] === R[Str, Int]`).
        (
            ValueView::ParametricRole {
                base_name: a_base,
                type_args: a_args,
            },
            ValueView::ParametricRole {
                base_name: b_base,
                type_args: b_args,
            },
        ) => {
            a_base == b_base
                && a_args.len() == b_args.len()
                && a_args
                    .iter()
                    .zip(b_args.iter())
                    .all(|(x, y)| values_identical(x, y))
        }
        // A type made by `Metamodel::Primitives.create_type` is one object per
        // `id`, however many times the value was copied around.
        (ValueView::CustomType(a), ValueView::CustomType(b)) => a.id == b.id,
        // Two enum values: what the `eqv` fallback below decides for them
        // (its `Enum`/`Enum` arm is the value equality), without building its
        // cycle-tracking context per comparison -- `nqp::eqaddr($cmp,
        // Order::Less)` in a search loop asks this on every step.
        (ValueView::Enum { .. }, ValueView::Enum { .. }) => left == right,
        (ValueView::Package(name), ValueView::Int(0))
        | (ValueView::Int(0), ValueView::Package(name))
            if name.as_str() == "int" =>
        {
            true
        }
        (ValueView::Array(a, _), ValueView::Array(b, _)) => {
            crate::gc::Gc::ptr_eq(&a, &b) || a.which_id.get() == b.which_id.get()
        }
        (ValueView::Seq(a), ValueView::Seq(b)) => a.is_same_object(&b),
        // A List made by `.cache`/`.List` of a Seq is a view of its body: a
        // List of its own, not the array with equal elements.
        (ValueView::Seq(_), ValueView::Array(..)) | (ValueView::Array(..), ValueView::Seq(_)) => {
            false
        }
        (ValueView::Slip(a), ValueView::Slip(b)) => {
            // Empty is a singleton semantic value in Raku even when represented
            // by distinct empty Slip allocations.
            (a.is_empty_owned() && b.is_empty_owned()) || a.same_storage(&b)
        }
        (ValueView::LazyList(a), ValueView::LazyList(b)) => crate::gc::Gc::ptr_eq(&a, &b),
        // A Hash's identity is its never-reused `.WHICH` id, which a
        // read snapshot of the node keeps (`shared_snapshot`).
        (ValueView::Hash(a), ValueView::Hash(b)) => {
            crate::gc::Gc::ptr_eq(&a, &b) || a.which_id.get() == b.which_id.get()
        }
        // RakuAST nodes are Arc-backed model objects. Cloning a Value keeps
        // the same node allocation, while separately constructed but
        // structurally equal nodes get different allocations.
        (ValueView::RakuAst(a), ValueView::RakuAst(b)) => std::ptr::eq(a, b),
        (ValueView::Sub(a), ValueView::Sub(b)) => same_code_object(&a, &b),
        // `&CORE::name` taken while the program declares a routine of that name
        // is a tagged Sub (`Interpreter::core_routine_sub`); the core routine
        // itself is the by-name handle, and they are one object.
        (
            ValueView::Sub(sub),
            ValueView::Routine {
                package,
                name,
                is_regex: false,
                ..
            },
        )
        | (
            ValueView::Routine {
                package,
                name,
                is_regex: false,
                ..
            },
            ValueView::Sub(sub),
        ) => {
            sub.env.contains_key(crate::meta_ns::CORE_ROUTINE_KEY)
                && sub.package == package
                && sub.name == name
        }
        (ValueView::WeakSub(a), ValueView::WeakSub(b)) => crate::gc::WeakGc::ptr_eq(&a, &b),
        // A regex is a code object: identical only to an alias of itself, not
        // to another evaluation of the same literal (`eqv` stays structural).
        (
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_),
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_),
        ) => left.regex_identity() == right.regex_identity(),
        // `===` is `.WHICH eq .WHICH`: the BASE value's identity plus the
        // composed type. Comparing the raw `overrides` maps could never answer
        // True for two separately-built values, because every role application
        // stamps its own `__mutsu_role_seq__` — `(1 but A) === (1 but A)` was
        // False. `mixin_identity_key` drops that stamp (keeping only its order)
        // and the per-instance `__mutsu_attr__*` values, and keeps everything
        // else. The inner is compared by IDENTITY, not `eqv`: the base of
        // `[1, 2] but A` is a reference type, so two of them are not `===`
        // (raku agrees) even though they are `eqv`.
        // Two allomorphs compare by their halves, whatever is mixed into them
        // (`(<5> but R) === <5>`).
        (ValueView::Mixin(a_inner, a_mix), ValueView::Mixin(b_inner, b_mix))
            if crate::value::types::allomorph_type_name(a_inner, a_mix).is_some()
                && crate::value::types::allomorph_type_name(b_inner, b_mix).is_some() =>
        {
            values_identical(a_inner, b_inner)
                && match (
                    crate::value::types::allomorph_text(a_mix),
                    crate::value::types::allomorph_text(b_mix),
                ) {
                    (Some(a), Some(b)) => values_identical(a, b),
                    _ => false,
                }
        }
        (ValueView::Mixin(a_inner, a_mix), ValueView::Mixin(b_inner, b_mix)) => {
            values_identical(a_inner, b_inner)
                && crate::value::types::mixin_identity_key(a_mix)
                    == crate::value::types::mixin_identity_key(b_mix)
        }
        (ValueView::Mixin(_, _), _) | (_, ValueView::Mixin(_, _)) => false,
        (
            ValueView::Instance {
                class_name: a_class,
                id: a_id,
                attributes: a_attrs,
                ..
            },
            ValueView::Instance {
                class_name: b_class,
                id: b_id,
                attributes: b_attrs,
                ..
            },
        ) => {
            // Interned text, no allocation: this arm runs for every `===`
            // between two instances.
            let a_name = a_class.as_str();
            let b_name = b_class.as_str();
            // `===` is `$a.WHICH eq $b.WHICH`. When either side's class
            // overrides `WHICH`, that user answer decides identity — two
            // distinct objects with the same `WHICH` are `===`. The interpreter
            // deposits the computed string on the instance (a pure function
            // cannot run the method); see `InstanceAttrs::which_memo`.
            let a_which = left.user_which_memo();
            let b_which = right.user_which_memo();
            if a_which.is_some() || b_which.is_some() {
                // One side overriding `WHICH` and the other not is a plain
                // mismatch, which `Option` equality already gives us.
                return a_which == b_which;
            }
            if a_name == b_name && matches!(a_name, "PseudoStash" | "IO::Special") {
                left.eqv(right)
            } else if a_name == b_name && (a_name == "ObjAt" || a_name == "ValueObjAt") {
                // ObjAt/ValueObjAt instances are === when their WHICH content matches
                let a_val = a_attrs.as_map().objat_which();
                let b_val = b_attrs.as_map().objat_which();
                a_val == b_val
            } else if a_name == b_name && a_name == "IO::Handle" {
                // An `IO::Handle` value is a thin wrapper around an entry in the
                // interpreter's handle table, and mutsu re-wraps the same entry
                // into a fresh instance whenever a handle is handed back --
                // `$*OUT.open(:w)` returns the standard handle itself, which
                // raku reports as `=== $*OUT`. Two wrappers over the same table
                // id are therefore the same handle. An unopened handle
                // (`IO::Handle.new(:path($p))`) carries no id and keeps plain
                // instance identity, so two of those are not `===`.
                match (
                    a_attrs.as_map().get(crate::sym!("handle")),
                    b_attrs.as_map().get(crate::sym!("handle")),
                ) {
                    (Some(a_h), Some(b_h)) => a_h.to_string_value() == b_h.to_string_value(),
                    _ => a_id == b_id,
                }
            } else if a_name == b_name
                && a_attrs
                    .as_map()
                    .contains_key(crate::sym!("__mutsu_version_value"))
                && b_attrs
                    .as_map()
                    .contains_key(crate::sym!("__mutsu_version_value"))
            {
                // A Version subclass is a value type, like Version itself.
                value_which_key(left) == value_which_key(right)
            } else if a_name == b_name
                && crate::value::buf_class_names::is_blob_like_class(a_name)
                && let (Some(a_bytes), Some(b_bytes)) = (
                    crate::value::value_buf::buf_raw_bytes(&a_attrs),
                    crate::value::value_buf::buf_raw_bytes(&b_attrs),
                )
            {
                // A Blob is a value type, identified by its content.
                a_id == b_id || a_bytes == b_bytes
            } else if a_name == b_name
                && let (Some(a_held), Some(b_held)) = (
                    crate::value::numeric_payload::identity_payload_of(&a_attrs),
                    crate::value::numeric_payload::identity_payload_of(&b_attrs),
                )
            {
                // A subclass of a value type (Int, Str, Set, ...) is one too.
                a_id == b_id || values_identical(&a_held, &b_held)
            } else if a_name == b_name && matches!(a_name, "Date" | "DateTime") {
                // Date and DateTime are value types: their native WHICH is
                // derived from the calendar value, not the allocated instance.
                value_which_key(left) == value_which_key(right)
            } else if a_name == b_name
                && a_name.starts_with("Metamodel::")
                && a_name.ends_with("HOW")
            {
                // A metaobject (`.HOW`) is canonical per introspected type in raku:
                // `1.HOW === 2.HOW === Int.HOW` are all True (the same ClassHOW),
                // while `1.HOW === Num.HOW` is False. mutsu allocates a fresh HOW
                // instance per `.HOW` call, so compare by the introspected type
                // name (stored in the `name` attribute) rather than instance id.
                let a_val = a_attrs
                    .as_map()
                    .get(crate::sym!("name"))
                    .map(|v| v.to_string_value());
                let b_val = b_attrs
                    .as_map()
                    .get(crate::sym!("name"))
                    .map(|v| v.to_string_value());
                a_val == b_val
            } else {
                a_id == b_id
            }
        }
        // A Version's identity is its canonical string (`.WHICH` is
        // `Version|1.02.3`), so two versions that compare equal but are spelled
        // differently are NOT `===`: `v1.02.3 == v1.2.3` and they are `eqv`,
        // but `v1.02.3 === v1.2.3` is False.
        (ValueView::Version { .. }, ValueView::Version { .. }) => {
            left.to_string_value() == right.to_string_value()
        }
        // A Proxy is identified by its callbacks: a copy of the Value shares the
        // very same FETCH and STORE closures (`eqv` would compare what FETCH
        // answers, never the Proxy).
        (
            ValueView::Proxy {
                fetcher: a_fetch,
                storer: a_store,
                ..
            },
            ValueView::Proxy {
                fetcher: b_fetch,
                storer: b_store,
                ..
            },
        ) => values_same_object(a_fetch, b_fetch) && values_same_object(a_store, b_store),
        // Junction identity: each junction object is unique
        (
            ValueView::Junction { values: a_vals, .. },
            ValueView::Junction { values: b_vals, .. },
        ) => std::sync::Arc::ptr_eq(&a_vals, &b_vals),
        // Capture identity is NOT structural: a Capture's `.WHICH` keeps the
        // *container* identity of each captured element, so `\($a) === \($b)`
        // is False even when `$a` and `$b` hold equal values, while
        // `\(42) === \(42)` is True (both literal-value elements). A named
        // argument goes by its value: `\(:n($a)) === \(:n($b))`. This is
        // unlike `eqv`, which deconts and compares structurally.
        (
            ValueView::Capture {
                positional: ap,
                named: an,
            },
            ValueView::Capture {
                positional: bp,
                named: bn,
            },
        ) => {
            ap.len() == bp.len()
                && an.len() == bn.len()
                && ap
                    .iter()
                    .zip(bp.iter())
                    .all(|(x, y)| capture_part_identical(x, y))
                && an.iter().all(|(k, v)| {
                    bn.get(k).is_some_and(|bv| {
                        capture_part_identical(&v.deref_container(), &bv.deref_container())
                    })
                })
        }
        // Two mutable QuantHashes are identical only when they are one object;
        // two immutable ones when their elements are (#23278).
        (
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..),
        ) => {
            let (a, b) = (
                left.mutable_quanthash_which_id(),
                right.mutable_quanthash_which_id(),
            );
            a == b && (a.is_some() || left.eqv(right))
        }
        _ => left.eqv(right),
    }
}

/// Identity comparison that retains the container identity of each side.
/// Unlike a top-level `===` (which deconts a bound scalar to its value), two
/// `ContainerRef` cells are identical only when they are the same `Arc` (i.e.
/// bound to the same container), and a container can never be identical to a
/// plain value. Non-container values fall back to the normal value identity
/// rules. Used for Capture elements, and by the closure-return caller-env
/// writeback to detect a *binding* change (a `:=` promotion of a captured
/// name to a shared cell) even when the cell's inner value still compares
/// equal to the plain capture-time snapshot.
pub fn container_identity_identical(a: &Value, b: &Value) -> bool {
    match (a.view(), b.view()) {
        (ValueView::ContainerRef(x), ValueView::ContainerRef(y)) => crate::gc::Gc::ptr_eq(&x, &y),
        (ValueView::ContainerRef(_), _) | (_, ValueView::ContainerRef(_)) => false,
        // A Junction is an object of its own here: it does not thread over
        // the value on the other side.
        (ValueView::Junction { values: x, .. }, ValueView::Junction { values: y, .. }) => {
            std::sync::Arc::ptr_eq(&x, &y)
        }
        (ValueView::Junction { .. }, _) | (_, ValueView::Junction { .. }) => false,
        _ => values_identical(a, b),
    }
}

/// Whether two parts of a Capture are identical: a container is only itself,
/// and a Junction goes by its kind and the text of its eigenstates, as its
/// `.WHICH` does. Any other part goes by its value.
// Cost: that of `values_identical`; O(t) for two Junctions, t = their text.
fn capture_part_identical(a: &Value, b: &Value) -> bool {
    if let (
        ValueView::Junction {
            kind: a_kind,
            values: x,
        },
        ValueView::Junction {
            kind: b_kind,
            values: y,
        },
    ) = (a.view(), b.view())
    {
        return std::sync::Arc::ptr_eq(&x, &y)
            || a_kind == b_kind
                && x.len() == y.len()
                && x.iter()
                    .zip(y.iter())
                    .all(|(a, b)| a.to_string_value() == b.to_string_value());
    }
    container_identity_identical(a, b)
}

/// Whether `a` and `b` are the same `Array`/`Hash` node: a write through
/// either is seen by the other. Anything else is never "the same node".
// Cost: O(1).
pub fn same_aggregate_node(a: &Value, b: &Value) -> bool {
    match (a.view(), b.view()) {
        (ValueView::Hash(x), ValueView::Hash(y)) => crate::gc::Gc::ptr_eq(&x, &y),
        (ValueView::Array(x, _), ValueView::Array(y, _)) => crate::gc::Gc::ptr_eq(&x, &y),
        _ => false,
    }
}
