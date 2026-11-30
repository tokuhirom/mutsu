//! The array storage behind a list-ish `nqp::` value, shared by the list
//! ops of `nqp_ops_list.rs`, `nqp_ops_builtin.rs` and TRIR.

use super::nqp_ops_list::iteration_buffer_items_key;
use crate::runtime::{Interpreter, RuntimeError};
use crate::value::{ArrayData, ArrayKind, NqpElemKind, UniCodes, Value, ValueView};

/// The array a list-ish nqp value is backed by, as a `Value` that shares the
/// target's `Gc` node — so an in-place write through it is visible to every
/// other holder of the original.
///
/// A plain array answers for itself. A `Uni` answers `None`: its codepoints
/// are a packed `uint32` store ([`crate::value::UniCodes`]), reached through
/// [`with_uni_codes`] / [`with_uni_codes_mut`], the way a Buf's bytes are
/// reached through `value_buf`. An `IterationBuffer` answers with its element
/// array, vivified when absent: `nqp::create(IterationBuffer)` runs `CREATE`,
/// which by definition installs no attributes, so the buffer nqp code then
/// pushes onto has no storage yet. A Buf/Blob answers `None` — its elements
/// live behind `value_buf` and [`Interpreter::nqp_with_elems_mut`] routes those
/// separately.
pub(crate) fn nqp_backing_array(v: &Value) -> Option<Value> {
    match v.view() {
        ValueView::Array(..) => Some(v.clone()),
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => {
            if let Some(items) = attributes.as_map().get(iteration_buffer_items_key())
                && matches!(items.view(), ValueView::Array(..))
            {
                return Some(items.clone());
            }
            // Only an IterationBuffer (or a subclass, which `create_instance`
            // seeds with storage) has an items slot to vivify.
            if class_name != crate::sym!("IterationBuffer") {
                return None;
            }
            // One key into the shared cell, not a copy of the whole map
            // committed back (`InstanceAttrs::insert`, as `value_buf` writes).
            let fresh = Value::real_array(Vec::new());
            attributes.insert(iteration_buffer_items_key(), fresh.clone());
            Some(fresh)
        }
        _ => None,
    }
}

/// [`nqp_backing_array`] handed to `f` by reference: a plain array lends its
/// own node, so the common case pays no refcount pair for a
/// read or an in-place edit (ADR-0116 D2.2: that clone and its drop were
/// ~1.9 M instructions per 100 JSON::Fast records). An `IterationBuffer`
/// still goes through the owned form, which may vivify its storage.
// Cost: O(1) plus f.
pub(crate) fn with_nqp_backing_array<R>(v: &Value, f: impl FnOnce(&Value) -> R) -> Option<R> {
    if v.as_array_data().is_some() {
        return Some(f(v));
    }
    if v.as_uni().is_some() {
        return None;
    }
    match v.view() {
        // An attribute a lexical was bound to (`my $its := $!its`) reads back
        // as the shared cell around the buffer; the ops work on the buffer.
        ValueView::ContainerRef(..) => with_nqp_backing_array(&v.deref_container(), f),
        _ => nqp_backing_array(v).map(|array| f(&array)),
    }
}

/// The storage of a plain list, handed to `f` for an in-place edit. `None` for
/// anything else (a `Uni`, an `IterationBuffer`, a Buf/Blob, a non-list),
/// which the caller sends down its own path.
///
/// It skips [`push_elem`]'s Buf probe and
/// [`Interpreter::nqp_with_elems_mut`]'s closure layers. The edit is the same
/// one those make: same node, same `ArrayData` method.
// Cost: O(1) plus f.
#[inline]
pub(crate) fn with_list_data_mut<R>(
    v: &Value,
    f: impl FnOnce(&mut crate::value::ArrayData) -> R,
) -> Option<R> {
    // SAFETY: audited aliased in-place container write (see
    // value::aliased_mut and docs/gc-contents-mut-inventory.md) -- every
    // caller's `f` is a pure element edit (push/shift) that never
    // re-enters the interpreter, so no other borrow into the node is
    // live across it.
    v.as_array()
        .map(|(items, _)| f(unsafe { crate::value::gc_contents_mut(&items) }))
}

/// A `Uni`'s codepoint store, read in place. `None` for anything else. A
/// `Uni` bound into a container (`my $codes := ...`) reads through it.
// Cost: O(1) plus f.
// The bare-`Uni` test is inlined into every caller; anything else takes
// the out-of-line `view()` decode.
#[inline(always)]
pub(crate) fn with_uni_codes<R>(v: &Value, f: impl FnOnce(&UniCodes) -> R) -> Option<R> {
    // A bare `Uni` by its tag alone: `view()` decodes every kind through an
    // out-of-line match, which is most of a per-codepoint op's cost.
    if let Some(uni) = v.as_uni() {
        return Some(f(&uni.codes));
    }
    with_uni_codes_viewed(v, f)
}

/// [`with_uni_codes`] for anything but a bare `Uni`.
// Cost: O(1) plus f.
#[inline(never)]
fn with_uni_codes_viewed<R>(v: &Value, f: impl FnOnce(&UniCodes) -> R) -> Option<R> {
    match v.view() {
        ValueView::Uni(uni) => Some(f(&uni.codes)),
        ValueView::ContainerRef(..) => with_uni_codes(&v.deref_container(), f),
        _ => None,
    }
}

/// A `Uni`'s codepoint store, handed to `f` for an in-place edit, visible to
/// every holder of the `Uni` (they share its `Gc` node). `None` for anything
/// else.
// Cost: O(1) plus f.
// The bare-`Uni` test is inlined into every caller; anything else takes
// the out-of-line `view()` decode.
#[inline(always)]
pub(crate) fn with_uni_codes_mut<R>(v: &Value, f: impl FnOnce(&mut UniCodes) -> R) -> Option<R> {
    // `with_uni_inplace` answers a bare `Uni` by its tag alone, and carries
    // the audited aliased-write SAFETY argument. The closure is moved in only
    // once, so a non-Uni falls through by testing the tag first.
    if v.as_uni().is_some() {
        return v.with_uni_inplace(|uni| f(&mut uni.codes));
    }
    with_uni_codes_mut_viewed(v, f)
}

/// [`with_uni_codes_mut`] for anything but a bare `Uni`: a `Uni` bound into
/// a container (`my $codes := ...`) is edited through it.
// Cost: O(1) plus f.
#[inline(never)]
fn with_uni_codes_mut_viewed<R>(v: &Value, f: impl FnOnce(&mut UniCodes) -> R) -> Option<R> {
    if v.is_container_ref() {
        with_uni_codes_mut(&v.deref_container(), f)
    } else {
        None
    }
}

/// The `uint32` a `Uni` stores for an integer element: the low 32 bits, as a
/// MoarVM `uint32` VMArray slot keeps them.
// Cost: O(1).
#[inline]
pub(crate) fn uni_code_of(i: i64) -> u32 {
    i as u32
}

/// The element `nqp::` code reads back from a `Uni` slot.
// Cost: O(1).
#[inline]
pub(crate) fn uni_code_value(code: u32) -> Value {
    Value::int(i64::from(code))
}

/// Refuse a typed VMArray operation whose register kind differs from the
/// array's native element kind. Both append and indexed stores use this check.
// Cost: O(1) for a raw NQP list; O(n) for a declared type name of length n.
fn check_native_register(op: &str, target: &Value) -> Result<(), RuntimeError> {
    let (stem, supplied) = match op.split_once('_') {
        Some((stem @ ("push" | "bindpos"), supplied @ ("i" | "n" | "s" | "u"))) => {
            (stem, if supplied == "u" { "i" } else { supplied })
        }
        _ => return Ok(()),
    };
    let Some(data) = target.as_array_data() else {
        return Ok(());
    };
    let native_name = data
        .declared_type
        .as_deref()
        .and_then(|name| name.strip_prefix("array[")?.strip_suffix(']'));
    let expected = native_name
        .map(|name| match crate::native_types::native_family_name(name) {
            "num" => "n",
            "str" => "s",
            _ => "i",
        })
        .or(match data.nqp_elem {
            crate::value::NqpElemKind::Int => Some("i"),
            crate::value::NqpElemKind::Num => Some("n"),
            crate::value::NqpElemKind::Str => Some("s"),
            crate::value::NqpElemKind::Object => None,
        });
    let Some(expected) = expected.filter(|expected| *expected != supplied) else {
        return Ok(());
    };
    let register = match expected {
        "i" => "int",
        "n" => "num",
        _ => "string",
    };
    let operation = if stem == "bindpos" && expected == "i" {
        let bits = native_name
            .and_then(crate::native_types::native_type_bits)
            .unwrap_or(64);
        let signed = native_name.is_none_or(crate::native_types::is_signed_native);
        format!("bindpos {}{bits}", if signed { 'I' } else { 'U' })
    } else {
        stem.to_string()
    };
    Err(RuntimeError::new(format!(
        "MVMArray: {operation} expected {register} register"
    )))
}

/// Push a value onto an nqp list / native array in place. Returns the
/// pushed value itself (not the array) -- nqp's own `push`/`push_i`/
/// `push_s`/`push_n` all hand back the element just appended, which is what
/// lets idioms like `has-word`'s
/// `nqp::add_i(nqp::push_i(@positions,$pos),$move)` chain off it directly.
// Cost: O(1) amortized, plus O(n) for a native type name of length n.
pub(crate) fn push_elem(op: &str, target: &Value, val: Value) -> Result<Value, RuntimeError> {
    check_native_register(op, target)?;
    // A Buf encodes just the new element onto its storage (#7680, #9132);
    // the generic element editor below would decode and re-encode it whole.
    if let Some((class_name, attrs)) = crate::value::value_buf::buf_target(target) {
        let end = crate::value::value_buf::BufEnd::Back;
        crate::value::value_buf::extend_buf_elems(
            &attrs,
            class_name,
            std::slice::from_ref(&val),
            end,
        );
        return Ok(val);
    }
    if with_uni_codes_mut(target, |codes| codes.push(uni_code_of(crate::runtime::to_int(&val))))
        .is_some()
    {
        return Ok(val);
    }
    // An object store appends through `ArrayData`, which records the new
    // slot as present when the store tracks holes (#17662).
    if with_nqp_backing_array(target, |array| {
        with_list_data_mut(array, |data| data.push(val.clone()))
    })
    .flatten()
    .is_some()
    {
        return Ok(val);
    }
    Interpreter::nqp_with_elems_mut(op, target, |elems| elems.push(val.clone()))?;
    Ok(val)
}

/// `nqp::setelems` on a list's element storage `items` (`target` is the list
/// value that owns it): resize to `n`, the growth slots following the list's
/// own element type (#9235). An `nqp::list_i`/`_n`/`_s` grows with its native
/// zero, a native `array[T]` with 0 (CBOR::Simple presizes `array[num32].new`
/// this way), an `IterationBuffer` with a null object (`Mu`), and an object
/// `nqp::list` with null. ParaSeq's `nqp::setelems($output, 0)` empties an
/// `IterationBuffer` this way. The one implementation of the op for a list;
/// the general op and the `IterationBuffer` lane both call it.
// Cost: O(|n - e|) amortized, e = the current element count.
pub(crate) fn setelems_items(target: &Value, items: &crate::value::GcRef<'_, ArrayData>, n: usize) {
    let typed = typed_list_fill(items.nqp_elem);
    let native = items.has_native_backing()
        || items
            .declared_type
            .as_deref()
            .is_some_and(|t| t.starts_with("array["));
    // SAFETY: audited aliased in-place container write (see
    // value::aliased_mut); a resize never re-enters the interpreter, so no
    // borrow into the node is live across it.
    let data = unsafe { crate::value::gc_contents_mut(items) };
    match typed {
        Some(fill) => data.items_mut().resize(n, fill),
        None if native => data.items_mut().resize(n, Value::int(0)),
        None if matches!(
            target.view(),
            ValueView::Instance { class_name, .. } if class_name == crate::sym!("IterationBuffer")
        ) =>
        {
            // A grown `IterationBuffer` slot is a null object: a hole
            // holding the `Mu` marker, which `nqp::atpos` answers as null
            // and a `List` view iterates as `Mu` (#17662).
            data.grow_with_holes(n, Value::package(crate::symbol::wk::mu()));
        }
        None => data.items_mut().resize(n, Value::NIL),
    }
}

/// MoarVM's VMArray index rule, the one every positional `nqp::` op uses: a
/// negative index counts from the end, and one that still lands before the
/// start is an error. An index past the end is returned as is -- a read then
/// finds nothing, a write grows the list.
///
/// `nqp::atpos`, `atpos_i`/`_n`/`_s`, every `bindpos*`, `splice` and TRIR's
/// `atpos_i` resolve through here; each used to clamp a negative index to 0
/// (so `nqp::bindpos($l, -1, $v)` overwrote the FIRST element) or read it as
/// "absent".
// Cost: O(1).
pub(crate) fn resolve_index(idx: i64, len: usize) -> Result<usize, RuntimeError> {
    if idx >= 0 {
        return Ok(idx as usize);
    }
    let from_end = len as i64 + idx;
    if from_end < 0 {
        return Err(RuntimeError::new("MVMArray: Index out of bounds"));
    }
    Ok(from_end as usize)
}

/// A high-level `Array` is not a VMArray: rakudo's positional `nqp::` ops die on
/// one and want its `$!reified` storage, which mutsu hands out as a List-kind
/// alias of the same node (see `nqp_attr_value`). So an `Array`-kind value
/// reaching a positional op is the user's own `@a`. A `List` is
/// indistinguishable from a VMArray here and is accepted.
// Cost: O(1).
fn reject_high_level_array(target: &Value) -> Result<(), RuntimeError> {
    // A native array (`my int @a`, `array[num]`) IS a VMArray in rakudo.
    if let ValueView::Array(items, ArrayKind::Array | ArrayKind::ItemArray) = target.view()
        && !items
            .declared_type
            .as_deref()
            .is_some_and(|t| t.starts_with("array"))
    {
        return Err(RuntimeError::new(
            "This type (Array) does not support positional operations",
        ));
    }
    Ok(())
}

/// The element at `idx` of a list-ish nqp value (see [`resolve_index`]).
/// `Ok(None)` past the end, or when the value has no elements at all.
// Cost: O(1).
pub(crate) fn elem_at(target: &Value, idx: i64) -> Result<Option<Value>, RuntimeError> {
    reject_high_level_array(target)?;
    // A list-backed value answers its length and the element from one
    // lookup of its storage (an `IterationBuffer` reads its items attribute
    // once, not once for the length and again for the element).
    let view = target.is_iteration_buffer_view();
    if let Some(answer) = with_nqp_backing_array(target, |array| match array.as_array() {
        Some((items, _)) => Some(
            resolve_index(idx, items.len()).map(|i| Interpreter::array_elem_at(&items, i, view)),
        ),
        _ => None,
    })
    .flatten()
    {
        return answer;
    }
    let Some(len) = Interpreter::nqp_elems_len_of(target) else {
        return Ok(None);
    };
    let i = resolve_index(idx, len)?;
    Ok(Interpreter::nqp_elem_at(target, i))
}

/// What a growth slot of a typed nqp list holds (#9235): `nqp::list_i`,
/// `list_n` and `list_s` are native arrays, so a slot `setelems` or a
/// past-the-end `bindpos*` opens reads back as that type's zero -- the null
/// string for `list_s`. `None` for an object list, whose slots are null.
// Cost: O(1).
pub(crate) fn typed_list_fill(kind: NqpElemKind) -> Option<Value> {
    match kind {
        NqpElemKind::Object => None,
        NqpElemKind::Int => Some(Value::int(0)),
        NqpElemKind::Num => Some(Value::num(0.0)),
        NqpElemKind::Str => Some(Value::str(String::new())),
    }
}

/// The element kind of `target` when it is an nqp typed list (see
/// [`typed_list_fill`]); [`NqpElemKind::Object`] for anything else.
// Cost: O(1).
fn nqp_elem_kind(target: &Value) -> NqpElemKind {
    match target.view() {
        ValueView::Array(items, _) => items.nqp_elem,
        _ => NqpElemKind::Object,
    }
}

/// Store `val` at `idx` of a list-ish nqp value (see [`resolve_index`]),
/// growing it when `idx` is past the end: with the typed list's zero on an
/// `nqp::list_i`/`_n`/`_s` (see [`typed_list_fill`]), otherwise with the op's
/// own `fill`. A Buf/Blob encodes the one element in place. The shared body of
/// `nqp::bindpos` and its typed twins, which differ only in how they convert
/// `val` and what `fill` is.
// Cost: O(n) plus O(1) amortized; O(i - e) when growing, i = index,
// e = elements, n = native type name length.
pub(crate) fn bind_elem(
    op: &str,
    target: &Value,
    idx: i64,
    val: Value,
    fill: Value,
) -> Result<Value, RuntimeError> {
    reject_high_level_array(target)?;
    check_native_register(op, target)?;
    let len = Interpreter::nqp_elems_len_of(target).unwrap_or(0);
    let i = resolve_index(idx, len)?;
    if with_uni_codes_mut(target, |codes| codes.set(i, uni_code_of(crate::runtime::to_int(&val))))
        .is_some()
    {
        return Ok(val);
    }
    if let Some((_, attrs)) = crate::value::value_buf::buf_target(target)
        && crate::value::value_buf::set_buf_elem(&attrs, i, &val).is_some()
    {
        return Ok(val);
    }
    if let Some(view) = crate::runtime::CArrayView::of(target)
        && view.bind(i, &val).is_some()
    {
        return Ok(val);
    }
    let typed_fill = typed_list_fill(nqp_elem_kind(target));
    let fill = typed_fill.clone().unwrap_or(fill);
    // A native integer array (`my uint8 @u`) stores at its element width, as
    // an assignment to the element does: `nqp::bindpos_u(@u, 2, 513)` keeps 1.
    let val = match (target.view(), val.as_int()) {
        (ValueView::Array(data, _), Some(n)) => data
            .value_type
            .as_deref()
            .and_then(|t| crate::runtime::native_types::wrap_native_int_value(t, n))
            .unwrap_or(val),
        _ => val,
    };
    let stored = val.clone();
    // An object store binds through `ArrayData`, so the slots a bind past the
    // end grows are holes (nulls) rather than stored values (#17662).
    if typed_fill.is_none() && crate::runtime::nqp_ops_list::is_iteration_buffer(target) {
        let mut stored = Some(stored.clone());
        let bound = with_nqp_backing_array(target, |array| {
            with_list_data_mut(array, |data| {
                if data.has_native_backing() {
                    return false;
                }
                if data.len() <= i {
                    data.grow_with_holes(i + 1, Value::package(crate::symbol::wk::mu()));
                }
                data.mark_initialized(i);
                if let Some(v) = stored.take() {
                    data.live_mut()[i] = v;
                }
                true
            })
        })
        .flatten();
        if bound == Some(true) {
            return Ok(val);
        }
    }
    Interpreter::nqp_with_elems_mut(op, target, |elems| {
        if elems.len() <= i {
            elems.resize(i + 1, fill);
        }
        elems[i] = stored;
    })?;
    Ok(val)
}

/// `nqp::atpos_i`'s answer as a native int: the element at `idx` (see
/// [`resolve_index`]) coerced to an int, 0 past the end. The one body the
/// op table and TRIR's typed `AtPosI` share.
// Cost: O(1).
#[inline]
pub(crate) fn atpos_i(target: &Value, idx: i64) -> Result<i64, RuntimeError> {
    // A plain `nqp::list_i` IS an array, and that is what every scanner's
    // lookup table is: read it directly rather than through the backing
    // walk, which costs more than the read.
    if idx >= 0
        && let Some(items) = target.as_array_data()
    {
        return Ok(items.get(idx as usize).map_or(0, |e| {
            e.as_int().unwrap_or_else(|| crate::runtime::to_int(e))
        }));
    }
    if idx >= 0
        && let Some(code) = with_uni_codes(target, |codes| codes.get(idx as usize))
    {
        return Ok(code.map_or(0, i64::from));
    }
    Ok(elem_at(target, idx)?.map_or(0, |e| crate::runtime::to_int(&e)))
}
