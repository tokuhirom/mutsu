//! The argument side of a method-call plan's lane key
//! (`vm_method_call_plan`): which argument kinds a plan may be decided for,
//! the markers a key carries, and the key itself
//! ([`Interpreter::plain_lane_arg_keys_into`]).

#[cfg(doc)]
use super::vm_method_call_plan::MethodCallPlan;
use super::*;

/// An argument whose fast-path gate reading is fixed by its type key.
// Cost: O(1).
pub(super) fn plan_arg_kind_ok(arg: &Value) -> bool {
    // A named argument: a string-keyed Pair (not an internal `__mutsu_*` one,
    // which the gate refuses) whose value is itself scalar-like. The lane key
    // holds its name and its value's type key; the gate's named-parameter
    // reading (`named_param_fast_eligible`'s type check, `named_args_all_land`)
    // depends on nothing else for such a value, and container sharing into a
    // named parameter only arises for an Array/Hash value.
    if arg.is_string_pair_value()
        && let ValueView::Pair(key, value) = arg.view()
    {
        return !key.starts_with("__mutsu_") && plan_named_value_kind_ok(value);
    }
    // A shared cell (a caller variable an `is raw` / sigilless parameter
    // promoted, relayed onward: AttrX::Mooish's `Mu $instance is raw`). The
    // lane key marks its position (`plain_lane_arg_keys_into`) and keys its
    // contents, so a plan decided for a cell is replayed only for a cell in
    // the same position holding the same kind of value. Only a plain cell
    // holding a scalar-like value: an itemized or native-typed cell carries
    // a reading of its own.
    // A positional `Proxy` (AttrX::Mooish's `AttrProxy` handed to
    // `build-attr` / `store-with-cb`, #18321): the lane key holds a marker in
    // its position, never what it FETCHes. The gate's reading of it is fixed
    // by the parameter it binds -- a `Mu` container parameter keeps the Proxy
    // (`MethodContainerBind::Proxy`, re-classified on every replay of a plan
    // with container parameters), any other parameter FETCHes it on each call
    // in the binder -- and the lean frame refuses it per call
    // (`lean_args_ok`).
    if arg.is_proxy_value() {
        return true;
    }
    plan_named_value_kind_ok(arg)
}

/// A positional argument, or a named argument's value, whose gate reading
/// is fixed by its lane key: a scalar-like value, a plain cell holding one
/// (a variable passed as `:$x` or `k => $v` relays its container), or an
/// `Array`/`Hash` a plain `@`/`%` parameter shares (`:@point`). The lane key
/// marks a cell's and a typed container's position
/// ([`Interpreter::plain_lane_arg_keys_into`]), a named argument's included.
// Cost: O(1).
fn plan_named_value_kind_ok(arg: &Value) -> bool {
    if arg.is_container_ref() {
        return !arg.container_ref_is_itemized()
            && arg.native_container_type().is_none()
            && plan_scalar_kind_ok(&arg.deref_container());
    }
    plan_scalar_kind_ok(arg) || plan_aggregate_kind_ok(arg)
}

/// A positional `Array`/`List` or `Hash` argument whose gate reading is fixed
/// by its type key: a plain `@x`/`%x` parameter shares it as it is
/// (`light_aggregate_arg_admitted`), and a `$` parameter binds the container
/// itself, whatever variable it came from (`method_shares_container_into_scalar_param`).
/// A typed container (`my Int %h`) is keyed by its type metadata too
/// ([`Interpreter::plain_lane_arg_keys_into`]).
// Cost: O(1).
fn plan_aggregate_kind_ok(arg: &Value) -> bool {
    // From the tag (ADR-22594).
    if arg.is_array_view_value() {
        crate::vm::vm_light_aggregate_params::light_aggregate_arg_admitted('@', arg)
    } else if arg.is_hash_view_value() {
        crate::vm::vm_light_aggregate_params::light_aggregate_arg_admitted('%', arg)
    } else {
        false
    }
}

/// The marker a lane key carries when the call asked for a container
/// (`want_ref`, see `plain_method_lane_key`).
// Cost: O(1) after the first call.
pub(super) fn want_ref_marker() -> Symbol {
    static MARKER: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
    // A NUL cannot occur in a Raku type name (see `container_arg_marker`).
    *MARKER.get_or_init(|| Symbol::intern("\u{0}want-ref"))
}

/// The marker a lane key carries when the receiver is a type object (a
/// private call, see `plain_method_lane_key`), so it never shares a key with
/// the same call on an instance.
// Cost: O(1) after the first call.
pub(super) fn type_object_marker() -> Symbol {
    static MARKER: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
    // A NUL cannot occur in a Raku type name (see `container_arg_marker`).
    *MARKER.get_or_init(|| Symbol::intern("\u{0}type-object"))
}

/// The marker a qualified call's plan key carries (`vm_qualified_method_lane`),
/// so it never shares a key with a plain call's plan.
// Cost: O(1) after the first call.
pub(super) fn qualified_call_marker() -> Symbol {
    static MARKER: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
    // A NUL cannot occur in a Raku type name (see `container_arg_marker`).
    *MARKER.get_or_init(|| Symbol::intern("\u{0}qualified"))
}

/// The marker a lane key carries for a shared-cell argument, one symbol per
/// argument position (see [`Interpreter::plain_lane_arg_keys_into`]).
// Cost: O(1) after the first call per position.
fn container_arg_marker(position: usize) -> Option<Symbol> {
    const POSITIONS: usize = 8;
    static MARKERS: [std::sync::OnceLock<Symbol>; POSITIONS] =
        [const { std::sync::OnceLock::new() }; POSITIONS];
    let cell = MARKERS.get(position)?;
    // A NUL cannot occur in a Raku type name, so the marker never reads as
    // the key of an argument.
    Some(*cell.get_or_init(|| Symbol::intern(&format!("\u{0}container-arg\u{0}{position}"))))
}

/// Push the marker a lane key carries for a typed `Array`/`Hash` argument
/// and its value, key and declared type names, so two typed containers share
/// a key only when their type metadata is the same. Nothing for an untyped
/// one.
// Cost: O(1) for an untyped container, else three type-name interns.
fn push_typed_aggregate_marker(arg: &Value, keys: &mut Vec<Symbol>) {
    let mut push = |types: [&Option<String>; 3]| {
        if types.iter().all(|ty| ty.is_none()) {
            return;
        }
        // A NUL cannot occur in a Raku type name (see `container_arg_marker`).
        keys.push(crate::sym!("\u{0}typed-aggregate"));
        keys.extend(types.map(|ty| match ty {
            Some(name) => Symbol::intern(name),
            None => crate::sym!("\u{0}no-type"),
        }));
    };
    if let Some((items, _)) = arg.as_array() {
        push([&items.value_type, &items.key_type, &items.declared_type]);
    } else if let Some(map) = arg.as_hash() {
        push([&map.value_type, &map.key_type, &map.declared_type]);
    }
}

/// A positional value whose gate reading is fixed by its type key.
// Cost: O(1).
fn plan_scalar_kind_ok(arg: &Value) -> bool {
    matches!(
        arg.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Rat(..)
            | ValueView::Bool(_)
            | ValueView::Nil
            | ValueView::Package(_)
            | ValueView::Instance { .. }
            // A Capture argument is keyed as the class `Capture`
            // (`multi_arg_type_keys_impl`); the fast binder type-checks it
            // per call like any instance, and no gate reading looks inside
            // it (AttrX::Mooish's `store-with-cb(..., \( :builder ))`).
            | ValueView::Capture { .. }
            // A code object is keyed by its type (`Sub`, `Block`,
            // `WhateverCode`), which is all a parameter's check reads of it;
            // one with a sub-signature (`&f:(Int)`) keeps the general binder.
            | ValueView::Sub(_)
            // An enum value is keyed by its enum and its member
            // (`multi_arg_type_keys_impl`), which fix the value.
            | ValueView::Enum { .. }
    )
}

impl Interpreter {
    /// The plain-method lane's argument key: the arguments' type keys
    /// ([`Self::multi_arg_type_keys_into_with_named`], which keys a shared
    /// cell by its contents), then one marker per argument that is a shared
    /// cell. `false` when an argument has no key, or a cell sits past the
    /// eighth position.
    ///
    /// The marker is what lets a [`MethodCallPlan`] be decided for a call
    /// that relays a cell: without it a cell and a plain value of the same
    /// type share a key, so the plan one of them installed would replay for
    /// the other, whose fast-path gate reading may differ.
    // Cost: O(a), a = arguments.
    pub(super) fn plain_lane_arg_keys_into(
        &mut self,
        args: &[Value],
        keys: &mut Vec<Symbol>,
    ) -> bool {
        if !self.multi_arg_type_keys_into_with_named(args, keys) {
            return false;
        }
        for (position, arg) in args.iter().enumerate() {
            // A named argument's value is keyed as a positional one is: its
            // cell and typed-container markers sit at the argument's position.
            // The tag test first: `view()` of a lazy `Match` (an action's
            // `$/`) would build its whole capture tree.
            let arg = match arg.is_string_pair_value().then(|| arg.view()) {
                Some(ValueView::Pair(_, value)) => value,
                _ => arg,
            };
            // An `Array`/`Hash` is keyed by its type alone, so one whose gate
            // reading differs from a plain one's has no key: a typed
            // container (its element type binds with it), an object hash, a
            // shaped array (`plan_aggregate_kind_ok`).
            if arg.is_array_view_value() || arg.is_hash_view_value() {
                if !plan_aggregate_kind_ok(arg) {
                    return false;
                }
                // A typed container (`has C %.children`, `my Int @a`) is
                // keyed by its exact element/key/declared types as well, so
                // a plan decided for it replays only for a container whose
                // type metadata, and so whose gate reading, is the same.
                push_typed_aggregate_marker(arg, keys);
            }
            if arg.is_container_ref() {
                let Some(marker) = container_arg_marker(position) else {
                    return false;
                };
                keys.push(marker);
            }
        }
        true
    }
}
