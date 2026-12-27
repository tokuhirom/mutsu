use super::*;
use crate::runtime::native_elements::{native_element_type, native_splice_values};

/// Run `f` on the data of the array the place resolves to, through its shared
/// node (container identity, §3), and answer what it answers; `None` when the
/// name resolves to no array and `target` is not one a holder shares.
// Cost: O(1) plus `f`.
fn with_array_data<R>(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    target: &Value,
    f: impl FnOnce(&mut crate::value::ArrayData, ArrayKind) -> R,
) -> Option<R> {
    let mut f = Some(f);
    let resolved = place.slot(interp).and_then(|slot| {
        slot.with_array_mut(|arc_items, kind| {
            let f = f.take().expect("the closure runs once");
            f(crate::value::gc_data_mut(arc_items), *kind)
        })
    });
    if resolved.is_some() {
        return resolved;
    }
    // A shared array the name does not resolve to (a scalar holding an element's
    // array, `my $row = @grid[0]`): write it in place, as the by-name path does,
    // not into a detached copy.
    if matches!(target.view(), ValueView::Array(arc_items, _) if crate::gc::Gc::strong_count(&arc_items) > 1)
    {
        let f = f.take()?;
        return target.with_array_inplace(f);
    }
    None
}

/// `push`, `append`, `unshift`, `prepend`: add the arguments at an end.
// Cost: O(k) amortized, k = elements added; the rebuild of a name that no longer
// resolves to an array copies all e elements.
pub(super) fn grow(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    op: Op,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let name = place.name().map(str::to_string);
    let key = name.as_deref().unwrap_or("");
    let target = place.value().descalarize().clone();
    // The mutators below reallocate the backing buffer when the node is shared,
    // which orphans the pointer-keyed type metadata; re-attach it afterwards.
    let saved_meta = interp.types.container_type_metadata(&target);
    // `push` and `unshift` take each argument as one element (a lone `Slip` is
    // spread); `append` and `prepend` flatten a single iterable argument (the
    // one-argument rule), and several arguments are appended as they are.
    // The deferred `Seq` a lone `.append((1,2).map(...))` flattens (ADR-0058) is
    // reified first; one stored as an element stays unread.
    if matches!(op, Op::Append)
        && let [source] = args
        && !matches!(source.view(), ValueView::LazyList(list) if list.is_itemized())
        && Interpreter::is_lazy_for_coerce(source)
    {
        return Err(RuntimeError::cannot_lazy_with_action("push", "Array"));
    }
    if matches!(op, Op::Prepend) && args.len() == 1 && crate::builtins::is_infinite_range(&args[0])
    {
        return Err(RuntimeError::typed_msg(
            "X::Cannot::Lazy",
            "Cannot eagerly prepend an infinite range",
        ));
    }
    // The one Seq `append` / `prepend` iterates is consumed by it.
    let one_arg = matches!(op, Op::Append | Op::Prepend) && args.len() == 1;
    let owned;
    let args = if one_arg {
        owned = [interp.own_seq_for_store(args[0].clone(), '@')?];
        &owned[..]
    } else {
        args
    };
    let args: Vec<Value> = args
        .iter()
        .map(|arg| match arg.view() {
            // An itemized Seq (`.append($s)`) is one element, whole and unread.
            ValueView::Seq(body) if matches!(body.view(), crate::value::SeqView::ItemSeq) => {
                Ok(arg.clone())
            }
            ValueView::Seq(body) if one_arg && body.needs_touch() => {
                interp.reify_seq_body(&body).map(Value::seq)
            }
            // An on-demand pull list (`Channel.list`, a supply's `.list`)
            // has nothing cached until pulled; it flattens like any other
            // List argument, so read it to its end first.
            ValueView::LazyList(ll) if ll.is_finite_cat_pull() => {
                interp.force_lazy_list_vm(&ll).map(Value::array)
            }
            _ if one_arg => interp.list_subclass_operand(arg),
            _ => Ok(arg.clone()),
        })
        .collect::<Result<_, _>>()?;
    // A native array's one-argument `append` candidate takes any Iterable,
    // itemized or not, and adds its elements (rakudo's `array.append(\value)`),
    // where an `Array` -- and a native array's `prepend` -- keeps an itemized
    // argument whole (#14232).
    let args = if op == Op::Append
        && args.len() == 1
        && saved_meta.as_ref().is_some_and(|meta| {
            crate::runtime::native_types::is_native_array_element_type(&meta.value_type)
        }) {
        vec![crate::value::flat::deitemize_flat_operand(&args[0])]
    } else {
        args
    };
    let values = match op {
        Op::Push | Op::Unshift => Interpreter::normalize_push_unshift_args(args),
        _ => crate::runtime::flatten_append_args(args),
    };
    let mut refused = None;
    let values = if let Some(native) = native_element_type(interp, name.as_deref(), &target) {
        let growth = interp.native_growth(&native, op.name(), values);
        refused = growth.refused;
        growth.values
    } else {
        grown_object_elements(interp, name.as_deref(), &target, values)?
    };
    // ADR-0040: itemize per element, after the one-argument rule's decision, so
    // a single pushed aggregate becomes one itemized element.
    let values: Vec<Value> = values.into_iter().map(Interpreter::itemize_value).collect();
    let result = if op == Op::Push && name.as_deref().is_some_and(|n| n.starts_with('@')) {
        // Thread-aware, name-keyed: a compunit's unit-lexical cell, an `our`
        // package array and the shared store are all found by the name.
        interp.push_to_shared_var(key, values, &target)
    } else {
        grow_in_place(interp, place, op, &target, values)
    };
    if name.is_some() {
        interp.reattach_array_type_metadata(key, &saved_meta);
    }
    match refused {
        Some(err) => Err(err),
        None => Ok(result),
    }
}

/// The checked elements an object array takes for `values`. Storing `Nil`
/// into a fresh element resets it to the element default: `is default(...)`
/// first, then the declared element type object, else `Any` (ADR-0049).
// Cost: O(v) type checks, v = values.
fn grown_object_elements(
    interp: &mut Interpreter,
    name: Option<&str>,
    target: &Value,
    values: Vec<Value>,
) -> Result<Vec<Value>, RuntimeError> {
    let values = checked_elements(interp, name, target, values)?;
    if !values.iter().any(Value::is_nil) {
        return Ok(values);
    }
    let default = interp
        .assign_store_nil_default(None, name.unwrap_or(""), target)
        .map_err(|native| {
            native
                .with_first_refused(&values)
                .into_error(crate::value::NativeNilStoreOp::Grow)
        })?;
    Ok(values
        .into_iter()
        .map(|v| if v.is_nil() { default.clone() } else { v })
        .collect())
}

/// Add `values` at an end of the array the place resolves to, through its shared
/// node, or rebuild the array under the name when it resolves to none.
// Cost: O(k) amortized, k = elements added; the rebuild copies all e elements.
fn grow_in_place(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    op: Op,
    target: &Value,
    values: Vec<Value>,
) -> Value {
    let front = op.is_front();
    let mut pending = Some(values);
    let written = with_array_data(interp, place, target, |items, _| {
        let values = pending.take().expect("the closure runs once");
        if front {
            items.prepend_values(values);
        } else {
            items.extend(values);
        }
    });
    if written.is_some() {
        // The same node every holder shares, answered as the `Array` rather
        // than the item a `$` binding holds (`my $x = [1]; $x.push(2)` is
        // `[1, 2]`, not `$[1, 2]`).
        return match place.slot(interp).map(|slot| slot.view()) {
            Some(ValueView::Array(arc_items, kind)) => {
                Value::array_with_kind(crate::gc::Gc::clone(&arc_items), kind.decontainerize())
            }
            _ => target.clone(),
        };
    }
    // The name does not resolve to an array: build one from the receiver as the
    // call read it, and bind it under the name.
    let values = pending.take().expect("the closure did not run");
    let (mut items, kind) = match target.view() {
        ValueView::Array(v, kind) => (v.to_vec(), kind),
        _ => (Vec::new(), ArrayKind::Array),
    };
    if front {
        items.splice(0..0, values);
    } else {
        items.extend(values);
    }
    let result = Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(items)),
        kind,
    );
    place.assign(interp, result.clone());
    result
}

/// `pop` and `shift`: remove an element from an end and answer it, or answer a
/// `Failure` on an empty array.
// Cost: O(1) amortized (`ArrayData::pop` / `remove(0)` advances the front head
// offset, #9121); the rebuild of a name that no longer resolves to an array
// copies all e elements.
pub(super) fn shrink(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    op: Op,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let method = op.name();
    if !args.is_empty() {
        return Err(RuntimeError::new(format!(
            "Too many positionals passed; expected 1 argument but got {}",
            args.len() + 1
        )));
    }
    let name = place.name().map(str::to_string);
    let key = name.as_deref().unwrap_or("");
    let target = place.value().descalarize().clone();
    let saved_meta = interp.types.container_type_metadata(&target);
    let empty_what = empty_what(interp, name.as_deref());
    // `pop` has no end to reach on a lazy array.
    if op == Op::Pop
        && let Some(slot) = place.slot(interp)
        && let ValueView::Array(_, kind) = slot.view()
        && kind.is_lazy()
    {
        return Err(RuntimeError::cannot_lazy("pop"));
    }
    // Avoid `gc_data_mut` on an empty array: it would clone a shared node and
    // drop the native type metadata keyed by the old pointer, demoting
    // `array[num]` to a plain `Array`. The live array decides when the name
    // resolves to one, the receiver as the call read it otherwise.
    let live_empty = place.slot(interp).and_then(|slot| match slot.view() {
        ValueView::Array(a, _) => Some(a.is_empty()),
        _ => None,
    });
    let empty = live_empty
        .unwrap_or_else(|| matches!(target.view(), ValueView::Array(a, _) if a.is_empty()));
    if empty {
        return Ok(make_empty_array_failure_what(method, &empty_what));
    }
    let removed = with_array_data(interp, place, &target, |items, _| {
        if op == Op::Pop {
            items.pop()
        } else if items.is_empty() {
            None
        } else {
            Some(items.remove(0))
        }
    });
    let out = match removed {
        Some(Some(out)) => out,
        Some(None) => return Ok(make_empty_array_failure_what(method, &empty_what)),
        None => {
            // The name resolves to no array: remove from a copy of the receiver as
            // the call read it, and bind the rest under the name.
            let (mut items, kind) = match target.view() {
                ValueView::Array(v, kind) => (v.to_vec(), kind),
                _ => (Vec::new(), ArrayKind::Array),
            };
            if items.is_empty() {
                return Ok(make_empty_array_failure_what(method, &empty_what));
            }
            let out = if op == Op::Pop {
                items.pop().unwrap_or(Value::NIL)
            } else {
                items.remove(0)
            };
            let rebuilt = Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                kind,
            );
            place.assign(interp, rebuilt);
            out
        }
    };
    if name.is_some() {
        interp.reattach_array_type_metadata(key, &saved_meta);
    }
    Ok(out)
}

/// Resolve a splice position argument to a signed integer for validation.
// Cost: O(1).
fn resolve_splice_raw(v: &Value, len: usize) -> Option<i64> {
    match v.view() {
        ValueView::Int(i) => Some(i),
        _ if crate::runtime::utils::is_integer_value(v) => Some(crate::runtime::to_int(v)),
        ValueView::Whatever => Some(len as i64),
        ValueView::Str(s) => s.parse::<i64>().ok(),
        ValueView::Num(n) => Some(n as i64),
        // Allomorphic types (`IntStr`).
        ValueView::Mixin(inner, _) => resolve_splice_raw(inner, len),
        _ => None,
    }
}

/// Resolve the splice range `start..end` against `len`.
// Cost: O(1).
fn splice_range(len: usize, args: &[Value]) -> (usize, usize) {
    let start = args
        .first()
        .and_then(|v| resolve_splice_raw(v, len))
        .unwrap_or(0)
        .max(0) as usize;
    let start = start.min(len);
    let count = args
        .get(1)
        .and_then(|v| resolve_splice_raw(v, len))
        .unwrap_or(len.saturating_sub(start) as i64)
        .max(0) as usize;
    (start, (start + count).min(len))
}

/// Whether `v` is a valid splice offset or size: an `Int`, `Whatever` or a
/// callable (`*-1`).
// Cost: O(1).
fn is_valid_splice_index(v: &Value) -> bool {
    match v.view() {
        ValueView::Whatever | ValueView::Sub(..) | ValueView::WeakSub(..) => true,
        ValueView::Mixin(inner, _) => is_valid_splice_index(inner),
        _ => crate::runtime::utils::is_integer_value(v),
    }
}

/// The values a splice stores: its one-argument rule applied, checked against
/// the array's element type and coerced to it, as an assignment to an element
/// would be (Rakudo 2026.12 puts each one in a container carrying the array's
/// descriptor, so a wrong type is an `X::TypeCheck::Assignment`, #23480).
///
/// They are read out of `args` before the array is touched, so a self-splice
/// (`splice(@a, .., @a)`), which aliases the node, stores what was there.
// Cost: O(r) type checks, r = replacement elements.
fn splice_replacement(
    interp: &mut Interpreter,
    name: Option<&str>,
    target: &Value,
    args: &[Value],
) -> Result<Vec<Value>, RuntimeError> {
    if args.is_empty() {
        return Ok(Vec::new());
    }
    if let Some(native) = native_element_type(interp, name, target) {
        return native_splice_values(interp, &native, args);
    }
    // splice's own one-argument rule (a lone `Positional` flattens, several
    // arguments never do), ADR-0040 itemization and the ADR-0049 Nil-to-Any
    // decay all live in the one shared helper.
    // The array stores values: an element of another array (`|@b.map({ $_ })`)
    // comes in as its container.
    let values = crate::runtime::flatten_splice_replacement_args(args)
        .into_iter()
        .map(|value| value.deref_container())
        .collect();
    checked_elements(interp, name, target, values)
}

/// `splice(start?, count?, *@replacement)`: remove `count` elements at `start`,
/// insert the replacement there, and answer the removed elements as the same
/// typed container as the receiver.
// Cost: O(n + r + (e - s - n)), e = elements of the array, s = offset, n =
// removed, r = replacement elements; O(n + r) amortized at the front
// (`ArrayData::splice_live`).
pub(super) fn splice(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    args: &[Value],
) -> Result<Value, RuntimeError> {
    let name = place.name().map(str::to_string);
    let key = name.as_deref().unwrap_or("");
    let target = place.value().descalarize().clone();
    let saved_meta = interp.types.container_type_metadata(&target);
    // Pre-resolve callable arguments (`*-3`) before borrowing the array
    // mutably: the length is the live binding's.
    let arr_len = match place.slot(interp).map(|v| v.view()) {
        Some(ValueView::Array(v, ..)) => v.len(),
        _ => match target.view() {
            ValueView::Array(v, ..) => v.len(),
            _ => 0,
        },
    };
    // The offset and size are read: an element of an array (`|@b.map({ $_ })`)
    // comes in as its container.
    let mut read_args = args.to_vec();
    for arg in read_args.iter_mut().take(2) {
        *arg = arg.deref_container();
    }
    // A native array reads any value as an integer.
    if native_element_type(interp, name.as_deref(), &target).is_some() {
        // `Nil` as the size is the default: everything.
        if let Some(size) = read_args.get_mut(1).filter(|size| size.is_nil()) {
            *size = Value::WHATEVER;
        }
        for arg in read_args.iter_mut().take(2) {
            if !is_valid_splice_index(arg) {
                *arg = interp.call_reader(arg, "Int")?;
            }
        }
    }
    let args = read_args.as_slice();
    // Resolve a callable offset/count (`*-1`) against the array's length.
    let resolved_args = interp.resolve_splice_callable_args(arr_len, args)?;
    // The offset and size take `Int` (plus `Whatever`/`Callable`, resolved
    // above): a `Num`, `Str` or `Array` there matches no candidate and must throw
    // `X::Multi::NoMatch`, not coerce.
    for v in resolved_args.iter().take(2) {
        if !is_valid_splice_index(v) {
            return Err(
                crate::runtime::methods_signature_errors::builtin_method_no_match(
                    &target, "splice", args,
                ),
            );
        }
    }
    Interpreter::validate_splice_range(arr_len, &resolved_args)?;
    // A lazy replacement cannot be spliced in.
    {
        let type_name = match name.as_deref().and_then(|n| interp.var_type_constraint(n)) {
            Some(constraint)
                if crate::runtime::native_types::is_native_array_element_type(&constraint) =>
            {
                format!("array[{constraint}]")
            }
            Some(constraint) if !matches!(constraint.as_str(), "" | "Any" | "Mu") => {
                format!("Array[{constraint}]")
            }
            _ => "Array".to_string(),
        };
        // Several arguments are one element each, so a lazy one among them is
        // stored unread.
        let flattened = match args.get(2..) {
            Some([one]) => std::slice::from_ref(one),
            Some(several) if type_name.starts_with("array[") => several,
            _ => &[],
        };
        for arg in flattened {
            let has_lazy = match arg.view() {
                ValueView::Array(items, _) => items
                    .iter()
                    .any(crate::builtins::methods_0arg::is_value_lazy),
                _ => false,
            } || crate::builtins::methods_0arg::is_value_lazy(arg);
            if has_lazy {
                return Err(RuntimeError::typed(
                    "X::Cannot::Lazy",
                    [
                        (
                            "message".to_string(),
                            Value::str(format!("Cannot splice in a lazy list onto a {type_name}")),
                        ),
                        ("action".to_string(), Value::str_from("splice in")),
                    ]
                    .into_iter()
                    .collect(),
                ));
            }
        }
    }
    let new_items = splice_replacement(
        interp,
        name.as_deref(),
        &target,
        args.get(2..).unwrap_or(&[]),
    )?;
    let removed = splice_in_place(interp, place, &target, &resolved_args, new_items);
    if name.is_some() {
        interp.reattach_array_type_metadata(key, &saved_meta);
    }
    // Rakudo's `splice` answers the removed elements as the same typed
    // container as the receiver (`array[int]` splices to `array[int]`).
    let mut removed = Value::real_array(removed);
    if let Some(info) = &saved_meta {
        removed = interp.tag_container_metadata(removed, info.clone());
    }
    Ok(removed)
}

/// Splice the array the place resolves to, through its shared node, or rebuild
/// it under the name when it resolves to none.
// Cost: O(n + r + (e - s - n)), see `splice`.
fn splice_in_place(
    interp: &mut Interpreter,
    place: &mut ReceiverPlace<'_>,
    target: &Value,
    args: &[Value],
    new_items: Vec<Value>,
) -> Vec<Value> {
    // `@a.splice` / `@a.splice(0)` empties the array by giving it new storage.
    let takes_all = match args {
        [] => true,
        [start] => matches!(start.view(), ValueView::Int(0)),
        _ => false,
    };
    if takes_all && let ValueView::Array(node, _) = target.view() {
        crate::vm::hand_over_before_clear(&node);
    }
    let mut pending = Some(new_items);
    if let Some(removed) = with_array_data(interp, place, target, |items, _| {
        let (start, end) = splice_range(items.items().len(), args);
        let new_items = pending.take().expect("the closure runs once");
        items.splice_live(start, end, new_items)
    }) {
        return removed;
    }
    let mut items = match target.view() {
        ValueView::Array(v, ..) => v.to_vec(),
        _ => Vec::new(),
    };
    let (start, end) = splice_range(items.len(), args);
    let new_items = pending.take().expect("the closure did not run");
    let removed: Vec<Value> = items.splice(start..end, new_items).collect();
    place.assign(interp, Value::real_array(items));
    removed
}
