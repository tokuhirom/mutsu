//! `BIND-KEY` on a `Hash` and the six quant hashes, `BIND-POS` on an `Array`
//! (ADR-11276 slice 4, §9.41).
//!
//! Binding an element to a caller's *variable* (`%h.BIND-KEY('k', $x)`,
//! `@a.BIND-POS(0, $x)`, which `%h<k> := $x` and `@a[0] := $x` compile to)
//! stores a shared `ContainerRef` cell in the element and promotes `$x` into
//! the same cell, so a later `$x = ...` writes through to the element and vice
//! versa. That needs the call's argument sources, which the VM hands the row
//! through [`ReceiverPlace::arg_source`]; a call that did not come through the
//! VM carries none and stays with the cascade, which stores the immutable
//! bind marker for a literal source.
//!
//! Like the other subscript mutators the write goes **in place** through the
//! container's shared `Gc` node, so every holder of the hash or array sees the
//! bound element and the container's type metadata stays attached. A `Set`,
//! `Bag` or `Mix` (mutable or not) refuses with `X::Bind`.
//!
//! `BIND-POS` is the one-index form on a plain array whose source is a scalar
//! variable; a natively typed array (it cannot hold a boxed cell), a negative
//! index and a non-variable source decline to the cascade, which raises the
//! right error or stores the bind marker.

use crate::builtins::method_table::{Handler, MethodRow, Named, ReceiverPlace, RowFlags};
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueMap, ValueView};

macro_rules! row {
    ($owner:literal, $name:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 2,
            handler: Handler::Mut($handler),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

/// Whether a row of this name binds the element to the caller's variable
/// (`self.BIND-POS($pos, $lval)`, `$c.BIND-KEY($key, $lval)`), so its receiver
/// place must carry the call's argument sources, which a detached place or an
/// element's cell has none of.
// Cost: O(1), a short name compare.
pub(crate) fn binds_argument_source(name: &str) -> bool {
    matches!(name, "BIND-POS" | "BIND-KEY")
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("Hash", "BIND-KEY", hash_bind_key),
    row!("Array", "BIND-POS", array_bind_pos),
    row!("SetHash", "BIND-KEY", quanthash_bind_key),
    row!("BagHash", "BIND-KEY", quanthash_bind_key),
    row!("MixHash", "BIND-KEY", quanthash_bind_key),
    row!("Set", "BIND-KEY", quanthash_bind_key),
    row!("Bag", "BIND-KEY", quanthash_bind_key),
    row!("Mix", "BIND-KEY", quanthash_bind_key),
];

/// `Hash.BIND-KEY($key, $source)`: bind the pair to the caller's variable (or,
/// for a source that is not a variable, to a read-only cell holding the
/// value). An object hash keys by `.WHICH` and remembers the key object.
/// Answers the element: its container when it has a writable one.
// Cost: O(T + k) expected, T = key type check/coercion, k = key string length.
pub(super) fn hash_bind_key(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // A call through the VM names the caller's variables (the source, the
    // receiver); `self.BIND-KEY(...)` and the like bind on the shared node only.
    let through_vm = place.came_through_vm();
    let mut hash = place.value().deref_container().descalarize().clone();
    // A role mixed into the hash (`my %h does R`) wraps the hash's own storage:
    // the bind goes to that shared node, and the mixin stays.
    if let ValueView::Mixin(inner, _) = hash.view() {
        let inner = inner.as_ref().clone();
        hash = inner;
    }
    if !matches!(hash.view(), ValueView::Hash(..)) {
        return None;
    }
    if hash.is_immutable_map() {
        return Some(Err(RuntimeError::bind("Map")));
    }
    let source_var = place
        .arg_source(1)
        .filter(|_| through_vm)
        .map(str::to_string);
    let (value, install) = match bind_key_in(interp, &hash, args, source_var.as_deref()) {
        Ok(bound) => bound,
        Err(error) => return Some(Err(error)),
    };
    if through_vm {
        if let Some((name, cell)) = install {
            place.install_source_cell(interp, &name, cell);
        }
        place.reseat(interp);
    }
    if let Err(error) = interp.settle_self_bound_element(&args[1]) {
        return Some(Err(error));
    }
    Some(Ok(value))
}

/// Bind `args[1]` under key `args[0]` of `hash` (a `Hash` value), in place on
/// its shared node. `source_var` is the caller's variable behind the value,
/// when the call site named one; the cell to install for it is answered.
// Cost: O(1) expected for the hash write, plus the key normalisation.
pub(crate) fn bind_key_in(
    interp: &mut Interpreter,
    hash: &Value,
    args: &[Value],
    source_var: Option<&str>,
) -> Result<(Value, Option<(String, Value)>), RuntimeError> {
    let mut hash = hash.clone();
    let key_arg = interp.prepare_hash_key_arg(&hash, args[0].clone())?;
    let value = args[1].clone();
    let value_type = match hash.view() {
        ValueView::Hash(data) => data.value_type.clone(),
        _ => None,
    };
    if let Some(value_type) = value_type
        && !interp.declared_type_accepts(&value_type, &value)?
    {
        return Err(interp.typecheck_binding_parameter_failure("value", &value_type, &value));
    }
    let mut install: Option<(String, Value)> = None;
    let cell = interp.bind_key_source_cell(source_var, &value, &mut install);
    hash.with_hash_mut(|gc| {
        let data = crate::value::gc_data_mut(gc);
        let key = if data.key_type.is_some() {
            let key = crate::runtime::utils::value_which_key(&key_arg);
            data.original_keys
                .get_or_insert_with(ValueMap::default)
                .insert(key.clone(), key_arg.clone());
            key
        } else {
            key_arg.to_string_value()
        };
        data.map.insert(key, Value::container_ref(cell.clone()));
    });
    Ok((bound_answer(cell, value), install))
}

/// What a bind of an element to `cell`, which holds `value`, answers: the
/// container itself, or the value when nothing can be assigned to it.
// Cost: O(1).
fn bound_answer(cell: crate::gc::Gc<crate::value::ContainerCell>, value: Value) -> Value {
    if cell.is_readonly() {
        value
    } else {
        Value::container_ref(cell)
    }
}

/// `BIND-KEY` on a `Set`, `Bag`, `Mix` or their mutable forms: refused.
// Cost: O(1).
fn quanthash_bind_key(
    _interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let target = place.value().deref_container().descalarize().clone();
    let name = match target.view() {
        ValueView::Set(_, mutable) => ["Set", "SetHash"][mutable as usize],
        ValueView::Bag(_, mutable) => ["Bag", "BagHash"][mutable as usize],
        ValueView::Mix(_, mutable) => ["Mix", "MixHash"][mutable as usize],
        _ => return None,
    };
    Some(Err(RuntimeError::bind(name)))
}

/// `Array.BIND-POS($index, $source)`: bind element `$index` to the caller's
/// scalar variable, growing the array (the gap stays a hole). Answers the
/// element: its container when it has a writable one.
// Cost: O(1) amortized, in place (the element type is read off the node).
fn array_bind_pos(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !place.came_through_vm() {
        return None;
    }
    let source_var = place
        .arg_source(1)
        .filter(|n| !n.contains('\0'))?
        .to_string();
    let mut target = place.value().deref_container().descalarize().clone();
    // An `is Array` subclass instance keeps its elements in a storage array the
    // instance shares with every holder, so bind in that node.
    let storage = match target.view() {
        ValueView::Instance { attributes, .. } => attributes
            .as_map()
            .get(crate::runtime::instance_backing::InstanceBacking::Array.attr())
            .cloned(),
        _ => None,
    };
    if let Some(storage) = storage {
        target = storage;
    }
    let ValueView::Array(items, _) = target.view() else {
        return None;
    };
    // A natively typed array cannot hold a boxed cell: the cascade raises
    // "Cannot bind to a natively typed array".
    if items
        .value_type
        .as_deref()
        .is_some_and(crate::runtime::native_types::is_native_array_element_type)
    {
        return None;
    }
    let index = match args[0].view() {
        ValueView::Int(n) if n >= 0 => n as usize,
        ValueView::Num(f) if f >= 0.0 => f as usize,
        _ => return None,
    };
    let value = args[1].clone();
    if let Err(refusal) = interp.check_bound_element(&target, &value) {
        return Some(Err(refusal));
    }
    // Reuse the source variable's cell when it is already cell-bound (so all
    // aliases stay shared); otherwise promote it into a fresh one.
    let mut install: Option<(String, Value)> = None;
    let cell = interp.bind_key_source_cell(Some(&source_var), &value, &mut install);
    // SAFETY: audited aliased in-place container write (see value::aliased_mut);
    // no borrow into the node is live.
    let data = unsafe { crate::value::gc_contents_mut(&items) };
    data.store_element(index, Value::container_ref(cell.clone()));
    if let Some((name, cell)) = install {
        place.install_source_cell(interp, &name, cell);
    }
    place.reseat(interp);
    if let Err(error) = interp.settle_self_bound_element(&args[1]) {
        return Some(Err(error));
    }
    Some(Ok(bound_answer(cell, value)))
}
