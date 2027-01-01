//! `Any`'s coercions to the quantity, map and sequence types, `Any.slice`,
//! `Mu.take` and `Bag.new-from-pairs`, as rows the MRO walk finds
//! (ADR-11276 §9.134, §9.135).
//!
//! Each is `OWNER_ONLY`: the guard step's shape tables never list it, so a
//! plain receiver keeps the native answer it had (the pure cascades, or the
//! pure row a twin stands behind: `Any.List`, `Any.hash`), and only the
//! by-name cascade's MRO walk (`any_list_method_by_mro`) reaches it, for the
//! receivers and calls those decline. The handlers are the bodies of the arms
//! they replace.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::method_table::Named;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueMap, ValueView};

type Answer = Option<Result<Value, RuntimeError>>;

const LATE: RowFlags = RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK);

macro_rules! late {
    ($owner:literal, $name:literal, $arity:literal, $flags:expr, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Interp($handler),
            flags: $flags,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    late!("Any", "Seq", 0, LATE.or(RowFlags::LAZY_OK), seq),
    late!("Any", "List", 0, LATE, list),
    late!(
        "Any",
        "Set",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        set
    ),
    late!(
        "Any",
        "SetHash",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        set_hash
    ),
    late!(
        "Any",
        "Bag",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        bag
    ),
    late!(
        "Any",
        "BagHash",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        bag_hash
    ),
    late!(
        "Any",
        "Mix",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        mix
    ),
    late!(
        "Any",
        "MixHash",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        mix_hash
    ),
    late!("Any", "Map", 0, LATE.or(RowFlags::PULL_ONE), map),
    late!(
        "Any",
        "Hash",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        hash_coerce
    ),
    late!(
        "Any",
        "hash",
        0,
        LATE.or(RowFlags::CONSUMES).or(RowFlags::PULL_ONE),
        hash
    ),
    late!(
        "Any",
        "slice",
        0,
        RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::SLURPY),
        slice
    ),
    late!(
        "Seq",
        "slice",
        0,
        RowFlags::OWNER_ONLY
            .or(RowFlags::CONSUMES)
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::SLURPY),
        slice
    ),
    late!("Mu", "take", 0, LATE, take),
    late!(
        "Bag",
        "new-from-pairs",
        0,
        LATE.or(RowFlags::ANY_ARGS)
            .or(RowFlags::SLURPY)
            .or(RowFlags::ANY_NAMED),
        new_from_pairs
    ),
    late!(
        "BagHash",
        "new-from-pairs",
        0,
        LATE.or(RowFlags::ANY_ARGS)
            .or(RowFlags::SLURPY)
            .or(RowFlags::ANY_NAMED),
        new_from_pairs
    ),
];

// Cost: O(n), n = elements of the receiver.
fn seq(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.dispatch_seq_coercion(t.clone()))
}

// Cost: O(n), n = elements of the receiver.
fn list(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // A `Channel` drains its items (blocking receives), not one-item-wraps:
    // its own coercion answers it.
    if matches!(t.view(), ValueView::Channel(_)) {
        return None;
    }
    // Like .list, a Supply's List coercion pulls the values it emits.
    if let Some(list) = i.supply_materialize(t, false) {
        return Some(list);
    }
    // A shaped array flattens all its dimensions, an uninitialized slot read
    // as the container's type default.
    if let Some(flat) = i.shaped_flatten_with_default(t) {
        return Some(Ok(Value::array(flat)));
    }
    Some(i.dispatch_list_coercion(t.clone()))
}

// Cost: O(n), n = elements of the receiver.
fn set(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.dispatch_to_set_with_what(t.clone(), "Set"))
}

// Cost: O(n), n = elements of the receiver.
fn set_hash(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // `.SetHash` of a SetHash is the object itself (#23278).
    if matches!(t.view(), ValueView::Set(_, true)) {
        return Some(Ok(t.clone()));
    }
    Some(
        i.dispatch_to_set_with_what(t.clone(), "SetHash")
            .map(|set| set.quanthash_with_mutability(true)),
    )
}

// Cost: O(n), n = elements of the receiver.
fn bag(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.dispatch_to_bag_with_what(t.clone(), "Bag"))
}

// Cost: O(n), n = elements of the receiver.
fn bag_hash(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // `.BagHash` of a BagHash is the object itself (#23278).
    if matches!(t.view(), ValueView::Bag(_, true)) {
        return Some(Ok(t.clone()));
    }
    Some(
        i.dispatch_to_bag_with_what(t.clone(), "BagHash")
            .map(|bag| bag.quanthash_with_mutability(true)),
    )
}

// Cost: O(n), n = elements of the receiver.
fn mix(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    Some(i.dispatch_to_mix_with_what(t.clone(), "Mix"))
}

/// `.MixHash` is `.Mix` plus the mutable flag and embedded `MixHash` type
/// metadata; the metadata lives in the `Mix` Arc, so the whole coercion is a
/// pure value op shared with the VM native path.
// Cost: O(n), n = elements of the receiver.
fn mix_hash(_: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // `.MixHash` of a MixHash is the object itself (#23278).
    if matches!(t.view(), ValueView::Mix(_, true)) {
        return Some(Ok(t.clone()));
    }
    Some(crate::builtins::quanthash_coerce::to_mixhash(t.clone()))
}

// Cost: O(n), n = elements of the receiver.
fn map(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if let ValueView::Package(name) = t.view() {
        if i.type_matches_value("Map", t) {
            return Some(Ok(if name == crate::sym!("Hash") {
                Value::package(crate::sym!("Map"))
            } else {
                t.clone()
            }));
        }
        // These read the elements of the invocant.
        let name = name.resolve();
        if matches!(
            name.as_str(),
            "Set" | "SetHash" | "Bag" | "BagHash" | "Mix" | "MixHash" | "Pair"
        ) {
            return Some(Err(RuntimeError::attributes_of_type_object(&name)));
        }
        return Some(Err(crate::builtins::map_hash_coerce::odd_number_error(
            1,
            Some(t),
        )));
    }
    // `Map.new` takes an object that is no `Iterable` as one item.
    if let Some(object) = plain_object(i, t) {
        if !i.type_matches_value("Iterable", &object) {
            return Some(Err(i.odd_object_error(&object)));
        }
        let hash = i.coerce_object_to_hash(object);
        return Some(hash.and_then(crate::builtins::map_hash_coerce::to_map));
    }
    // A list is read as `Map.new` reads it.
    if matches!(
        t.view(),
        ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
    ) || t.is_range() && !crate::builtins::methods_0arg::is_infinite_range(t)
    {
        let list = std::slice::from_ref(t);
        return Some(i.try_native_hash_construct(crate::sym!("Map"), &None, list));
    }
    if let Some(items) = super::any_list_hash::list_runs_str(t) {
        return Some(
            i.build_hash_from_items_warning(items)
                .and_then(crate::builtins::map_hash_coerce::to_map),
        );
    }
    Some(crate::builtins::map_hash_coerce::to_map(t.clone()))
}

// Cost: O(n), n = elements of the receiver.
fn hash_coerce(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // `.Hash` on the `Any` type object (an uninitialized `my $d`) or on `Nil`
    // is the empty hash, like the `.hash` method.
    if t.is_any_type_object() || t.is_nil() {
        return Some(Ok(Value::hash(ValueMap::default())));
    }
    // A hash's type object is itself; any other one has no elements.
    if let ValueView::Package(name) = t.view() {
        return Some(Ok(if name == crate::sym!("Map") {
            Value::package(crate::sym!("Hash"))
        } else if i.type_matches_value("Map", t) {
            t.clone()
        } else {
            Value::hash(ValueMap::default())
        }));
    }
    if let Some(hash) = own_or_plain_hash(i, t) {
        return Some(hash);
    }
    if let Some(items) = super::any_list_hash::list_runs_str(t) {
        return Some(i.build_hash_from_items_warning(items));
    }
    Some(crate::builtins::map_hash_coerce::to_hash(t.clone(), true))
}

/// The object in `t`, when its class has no built-in parent.
// Cost: O(d), d = MRO depth.
fn plain_object(i: &mut Interpreter, t: &Value) -> Option<Value> {
    let object = t.deref_container();
    let object = object.descalarize();
    let ValueView::Instance { class_name, .. } = object.view() else {
        return None;
    };
    i.types
        .is_user_class_with_built_in_roles(class_name.as_str())
        .then(|| object.clone())
}

/// `.hash` of such an object: what its `iterator` or `list` yields, as
/// `my % = $object` stores it. `None` for any other receiver.
// Cost: O(d + n), d = MRO depth, n = elements the object lists.
fn plain_object_hash(i: &mut Interpreter, t: &Value) -> Answer {
    let object = plain_object(i, t)?;
    Some(i.coerce_object_to_hash(object))
}

/// What `.Hash` of such an instance starts from: its own `hash`,
/// where the class has one.
// Cost: as `plain_object_hash`, or one call of the method.
fn own_or_plain_hash(i: &mut Interpreter, t: &Value) -> Answer {
    let object = t.deref_container();
    let object = object.descalarize();
    if let ValueView::Instance { class_name, .. } = object.view()
        && i.has_user_method(class_name.as_str(), "hash")
    {
        return Some(i.try_compiled_method_or_interpret(object.clone(), "hash", Vec::new()));
    }
    plain_object_hash(i, t)
}

/// The `.hash` of a `Map` or `Hash` subclass instance is the interpreter's, so
/// this row declines it.
// Cost: O(n), n = elements of the receiver.
fn hash(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    if let Some(hash) = plain_object_hash(i, t) {
        return Some(hash);
    }
    if matches!(t.view(), ValueView::Instance { .. }) {
        return None;
    }
    if let Some(items) = super::any_list_hash::list_runs_str(t) {
        return Some(i.build_hash_from_items_warning(items));
    }
    Some(i.dispatch_to_hash(t.clone()))
}

/// `Any.slice(*@indices)`: the elements at the given 0-based indices, in
/// order. The indices are flattened (a list or a `Range` contributes each of
/// its elements) and must ascend strictly, as Rakudo's iterator demands
/// (`Provided index 0, which is lower than 3`); the first index past the end
/// ends the slice. No index is the empty `Seq`.
// Cost: O(n + k), n = elements of the receiver, k = indices requested.
fn slice(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    let mut indices = Vec::new();
    for arg in args {
        if matches!(
            arg.view(),
            ValueView::Array(..) | ValueView::Seq(..) | ValueView::Slip(..)
        ) || arg.is_range()
        {
            indices.extend(crate::runtime::utils::value_to_list(arg));
        } else {
            // `Nil` reads as 0, with a warning.
            indices.push(if arg.is_nil() {
                match i.call_reader(arg, "Numeric") {
                    Ok(index) => index,
                    Err(error) => return Some(Err(error)),
                }
            } else {
                arg.clone()
            });
        }
    }
    if indices.is_empty() {
        return Some(Ok(Value::seq(Vec::new())));
    }
    let items = if let ValueView::Seq(arc) = t.view() {
        arc.to_vec()
    } else {
        crate::runtime::utils::value_to_list_for_receiver(t)
    };
    let mut result = Vec::with_capacity(indices.len());
    let mut next_min: i64 = 0;
    for index in indices {
        let index = index.to_f64().floor() as i64;
        if index < next_min {
            return Some(Err(RuntimeError::new(format!(
                "Provided index {index}, which is lower than {next_min}"
            ))));
        }
        let Some(item) = usize::try_from(index).ok().and_then(|i| items.get(i)) else {
            break;
        };
        result.push(item.clone());
        next_min = index + 1;
    }
    Some(Ok(Value::seq(result)))
}

/// `Mu.take`: the receiver taken into the enclosing `gather`, and returned.
// Cost: O(1).
fn take(i: &mut Interpreter, t: &Value, _: &[Value], _: Named<'_>) -> Answer {
    // `Mu.take` is `take self`: the statement's semantics, including the
    // `X::ControlFlow` outside a gather and a `CONTROL` that handles `CX::Take`.
    Some(i.take_statement(t.clone()).map(|()| t.clone()))
}

/// `Bag.new-from-pairs(...)` / `BagHash.new-from-pairs(...)`: the pairs'
/// values are the counts; an instance's call builds a value of its type.
// Cost: O(n), n = elements of the arguments.
fn new_from_pairs(i: &mut Interpreter, t: &Value, args: &[Value], _: Named<'_>) -> Answer {
    // A pair written as a named argument (`a => 3`) is one, and is ignored.
    Some(i.dispatch_new_from_pairs(t, args.to_vec()))
}
