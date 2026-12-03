//! The untyped list/hash `nqp::` ops, plus the two `p6*` bridge ops.
//!
//! Last link in the `nqp::` chain (`nqp_ops_str.rs` falls through to here).
//! Where `nqp_ops_text.rs` holds the *typed* native-list ops (`push_s`,
//! `atpos_i`, ...), this module holds their untyped twins (`nqp::push`,
//! `nqp::bindpos`) together with the queue ends (`pop_*`, `shift_*`) and the
//! ops that bridge the nqp level back to Raku values (`nqp::hash`,
//! `nqp::p6scalarwithvalue`, `nqp::p6bindattrinvres`).
//!
//! The immediate driver is upstream `JSON::Fast`, whose scanner and serializer
//! are written in these ops — see `docs/batteries/json-fast.md`.

use crate::runtime::{Interpreter, RuntimeError};
use crate::value::ValueMap;
use crate::value::value_buf;
use crate::value::{Value, ValueView};

/// The attribute an `IterationBuffer` instance keeps its elements in. Spelled
/// literally in the constructor (`build_native_iterationbuffer_value`) and the
/// method dispatch; named here because the nqp ops below have to vivify it.
pub(crate) const ITERATION_BUFFER_ITEMS: &str = "__mutsu_iterationbuffer_items";

/// [`ITERATION_BUFFER_ITEMS`] as an attribute key, interned once. The nqp list
/// ops probe it on every `push`/`bindattr` of a buffer, and a `&str` key
/// re-looks the name up in the interner each time (`AttrKey for &str`).
// Cost: O(1).
pub(crate) fn iteration_buffer_items_key() -> crate::symbol::Symbol {
    static KEY: std::sync::LazyLock<crate::symbol::Symbol> =
        std::sync::LazyLock::new(|| crate::symbol::Symbol::intern(ITERATION_BUFFER_ITEMS));
    *KEY
}

/// Whether `v` is an `IterationBuffer` or an instance of a subclass of one.
/// A subclass instance is recognised by the element storage
/// `Interpreter::create_instance` seeds into it.
// Cost: O(1).
pub(crate) fn is_iteration_buffer(v: &Value) -> bool {
    // A lazy Match is no buffer; its `view()` would materialize it.
    if v.is_lazy_match_value() {
        return false;
    }
    match v.view() {
        ValueView::Instance {
            class_name,
            attributes,
            ..
        } => {
            class_name == crate::sym!("IterationBuffer")
                || attributes
                    .as_map()
                    .get(iteration_buffer_items_key())
                    .is_some_and(|items| matches!(items.view(), ValueView::Array(..)))
        }
        _ => false,
    }
}

pub(crate) use super::nqp_backing::{nqp_backing_array, with_nqp_backing_array};
use super::nqp_backing::{uni_code_of, uni_code_value, with_uni_codes, with_uni_codes_mut};

fn iarg(args: &[Value], i: usize) -> i64 {
    args.get(i).map(crate::runtime::to_int).unwrap_or(0)
}

/// Re-point an `IterationBuffer` at `array`'s node, so the two are one store
/// from here on. `false` when `storage` is not a buffer whose backing can be
/// swapped (a plain array cannot — nothing owns the `Value` slot to rewrite).
fn repoint_backing_array(storage: &Value, array: &Value) -> bool {
    if let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = storage.view()
        && class_name == crate::sym!("IterationBuffer")
        && matches!(array.view(), ValueView::Array(..))
    {
        attributes.insert(iteration_buffer_items_key(), array.clone());
        return true;
    }
    false
}

impl Interpreter {
    /// Run `f` over a list-ish nqp value's elements in place. Covers a plain
    /// array, an `IterationBuffer` and a Buf/Blob; anything else is an error
    /// naming `op`.
    pub(crate) fn nqp_with_elems_mut<R>(
        op: &str,
        target: &Value,
        f: impl FnOnce(&mut Vec<Value>) -> R,
    ) -> Result<R, RuntimeError> {
        let mut f = Some(f);
        let edited = with_nqp_backing_array(target, |array| match array.as_array() {
            Some((items, _)) => {
                // SAFETY: audited aliased in-place container write (see
                // value::aliased_mut and docs/gc-contents-mut-inventory.md) —
                // `f` is a pure element edit (push/pop/shift/index) that never
                // re-enters the interpreter, so no other borrow into the node
                // is live across it.
                let data = unsafe { crate::value::gc_contents_mut(&items) };
                // The raw `Vec` editor does not keep a hole record (#17662):
                // record what a tail edit changed, so an appended slot reads
                // as present and a dropped one is forgotten.
                let before = data.len();
                let out = f.take().map(|f| f(data.items_mut()));
                let after = data.len();
                if let Some(initialized) = data.initialized.as_mut() {
                    if after > before {
                        initialized.extend(before..after);
                    } else if after < before {
                        initialized.retain(|&i| i < after);
                    }
                }
                out
            }
            _ => None,
        })
        .flatten();
        if let Some(r) = edited {
            return Ok(r);
        }
        // A `Uni` stores packed codepoints: an edit no direct op covers
        // (`splice`, `unshift`) sees them as elements and writes them back,
        // as a Buf's bytes are below. The common per-element ops (`shift_i`,
        // `push_i`, `atpos_i`, `bindpos_i`, `elems`, `pop_i`) do not come
        // here; each reaches the store directly.
        // Cost: O(e) for a Uni, e = codepoints.
        if let Some(f) = f.take_if(|_| matches!(target.deref_container().view(), ValueView::Uni(_)))
        {
            return with_uni_codes_mut(target, |codes| {
                let mut elems: Vec<Value> = codes.as_slice().iter().map(|&c| uni_code_value(c)).collect();
                let out = f(&mut elems);
                codes.replace(elems.iter().map(|v| uni_code_of(crate::runtime::to_int(v))));
                out
            })
            .ok_or_else(|| RuntimeError::new(format!("nqp::{op}: expected a Uni")));
        }
        // `f` is still here: the edit above took it only when it ran.
        if let Some(f) = f
            && let Some((_, attributes)) = crate::value::value_buf::buf_target(target)
            && let Some(r) = crate::value::value_buf::with_buf_elems_mut(&attributes, f)
        {
            return Ok(r);
        }
        Err(RuntimeError::new(format!(
            "nqp::{op}: expected a list, IterationBuffer or Buf/Blob, got {}",
            crate::runtime::value_type_name(target)
        )))
    }

    /// Remove the first element of a list-ish nqp value. A list goes through
    /// [`crate::value::ArrayData::shift_front`], which is amortized O(1)
    /// (#9121): JSON::Fast's `unjsonify-string` `shift_i`s every codepoint
    /// off a `Uni`, and `Vec::remove(0)` made that loop quadratic.
    fn nqp_shift_elem(op: &str, target: &Value) -> Result<Option<Value>, RuntimeError> {
        let shifted = with_nqp_backing_array(target, |array| match array.as_array() {
            Some((items, _)) => {
                // SAFETY: audited aliased in-place container write (see
                // `nqp_with_elems_mut`) — a pure element removal that never
                // re-enters the interpreter.
                let data = unsafe { crate::value::gc_contents_mut(&items) };
                // A hole shifts out as the null it is (#17662).
                let hole = data.initialized.is_some() && !data.is_empty() && data.hole_at(0);
                Some(data.shift_front().map(|v| if hole { Value::NIL } else { v }))
            }
            _ => None,
        })
        .flatten();
        if let Some(elem) = shifted {
            return Ok(elem);
        }
        if let Some(code) = with_uni_codes_mut(target, |codes| codes.shift()) {
            return Ok(code.map(uni_code_value));
        }
        if let Some((_, attrs)) = value_buf::buf_target(target)
            && let Some(elem) = value_buf::shift_buf_elem(&attrs)
        {
            return Ok(elem);
        }
        Self::nqp_with_elems_mut(op, target, |elems| {
            if elems.is_empty() {
                None
            } else {
                Some(elems.remove(0))
            }
        })
    }

    /// `nqp::shift` and its typed twins: remove and return the first element.
    /// Shared by the dispatch table and TRIR's typed `ShiftIO`, so the two
    /// cannot drift.
    pub(crate) fn nqp_shift(op: &str, target: &Value) -> Result<Value, RuntimeError> {
        // An `nqp::iterator` advances instead (`nqp_iter`).
        if super::nqp_iter::is_boot_iter(target) {
            return super::nqp_iter::iter_shift(target);
        }
        let elem = Self::nqp_shift_elem(op, target)?;
        Ok(coerce_like(op, elem))
    }

    /// `nqp::shift_i` as a native int: [`Self::nqp_shift`]'s removal and
    /// `coerce_like`'s `_i` conversion (an empty list answers 0), with no
    /// boxing and no reading of the op's name.
    pub(crate) fn nqp_shift_int(target: &Value) -> Result<i64, RuntimeError> {
        let elem = Self::nqp_shift_elem("shift_i", target)?;
        Ok(elem.map_or(0, |v| {
            v.as_int().unwrap_or_else(|| crate::runtime::to_int(&v))
        }))
    }

    /// How many elements a list-ish nqp value has, without materializing them.
    ///
    /// `nqp::elems` is a loop *condition* in nqp code (`while $i < elems($a)`),
    /// so answering it via [`Interpreter::nqp_elems_of`]'s whole-vector copy
    /// made every such loop quadratic in its own length.
    pub(crate) fn nqp_elems_len_of(target: &Value) -> Option<usize> {
        if let Some(len) = with_nqp_backing_array(target, |array| match array.as_array() {
            Some((items, _)) => Some(items.len()),
            _ => None,
        }) {
            return len;
        }
        if let Some(len) = with_uni_codes(target, |codes| codes.len()) {
            return Some(len);
        }
        if let Some((_, attributes)) = crate::value::value_buf::buf_target(target) {
            return crate::value::value_buf::buf_len(&attributes);
        }
        // An unmanaged CArray has no length; 0 makes a negative index an
        // out-of-bounds error and leaves a non-negative one to the C memory.
        crate::runtime::CArrayView::of(target).map(|_| 0)
    }

    /// `nqp::elems` as a native int, for TRIR's typed `ElemsO`: the in-place
    /// count when the value is list-ish, else the generic op (a Hash, a Str
    /// coerced by the op's own rules, ...).
    pub(crate) fn nqp_elems_count(&mut self, target: &Value) -> Result<i64, RuntimeError> {
        if let ValueView::Array(items, _) = target.view() {
            return Ok(items.len() as i64);
        }
        if let Some(n) = Self::nqp_elems_len_of(target) {
            return Ok(n as i64);
        }
        let Some(id) = crate::runtime::nqp_op_ids::nqp_op_id("elems") else {
            return Err(RuntimeError::new("nqp::elems is not registered"));
        };
        let r = self.dispatch_nqp_op_by_id(id, std::slice::from_ref(target))?;
        Ok(r.as_int().unwrap_or_else(|| r.to_f64() as i64))
    }

    /// One element of a list-ish nqp value, without materializing the rest —
    /// the O(1) read behind `nqp::atpos_i`, for the same reason as
    /// [`Interpreter::nqp_elems_len_of`].
    pub(crate) fn nqp_elem_at(target: &Value, idx: usize) -> Option<Value> {
        // A slot of an Array's `$!reified` storage that was never assigned is
        // null there (#12786).
        let view = target.is_iteration_buffer_view();
        if let Some(elem) = with_nqp_backing_array(target, |array| match array.as_array() {
            Some((items, _)) => Self::array_elem_at(&items, idx, view),
            _ => None,
        }) {
            return elem;
        }
        if let Some(code) = with_uni_codes(target, |codes| codes.get(idx)) {
            return code.map(uni_code_value);
        }
        if let Some((_, attributes)) = crate::value::value_buf::buf_target(target) {
            return crate::value::value_buf::buf_elem_at(&attributes, idx);
        }
        crate::runtime::CArrayView::of(target).and_then(|view| view.elem_at(idx))
    }

    /// Element `idx` of a list's storage: `None` past the end, and null
    /// (`Value::NIL`) for a never-assigned slot of an Array's `$!reified`
    /// view (`view`; #12786).
    // Cost: O(1).
    pub(crate) fn array_elem_at(
        items: &crate::value::ArrayData,
        idx: usize,
        view: bool,
    ) -> Option<Value> {
        // A hole is a null: a never-assigned slot of an Array's `$!reified`
        // view (`view`), or a slot `nqp::setelems` / a bind past the end grew
        // in a VM array's object storage (#17662).
        if (view || items.initialized.is_some()) && idx < items.len() && items.hole_at(idx) {
            return Some(Value::NIL);
        }
        items.get(idx).cloned()
    }

    /// The elements of a list-ish nqp value, read-only.
    pub(crate) fn nqp_elems_of(target: &Value) -> Option<Vec<Value>> {
        if let Some(elems) = with_nqp_backing_array(target, |array| match array.as_array() {
            Some((items, _)) => Some(items.to_vec()),
            _ => None,
        }) {
            return elems;
        }
        if let Some(elems) =
            with_uni_codes(target, |codes| codes.as_slice().iter().map(|&c| uni_code_value(c)).collect())
        {
            return Some(elems);
        }
        if let Some((_, attributes)) = crate::value::value_buf::buf_target(target) {
            return crate::value::value_buf::with_buf_elems(&attributes, |e| e.to_vec());
        }
        None
    }

    /// `nqp::bindattr($container, List, '$!reified', $storage)` and its Map
    /// `'$!storage'` twin: rakudo's List and Map are thin wrappers around a
    /// *separate* storage object, and nqp code installs one into the wrapper.
    /// mutsu has no wrapper — an Array/Hash IS its storage, which is already
    /// what `nqp_attr_value` answers a `'$!storage'` *read* with — so
    /// installing means the two values have to become ONE store: the container
    /// takes the storage's current contents, and the storage object is
    /// re-pointed at the container's node so later writes through either are
    /// seen by both.
    ///
    /// Both halves are load-bearing, because nqp code does it in both orders.
    /// `JSON::Fast`'s `hllize-list` installs an already-filled buffer into a
    /// fresh `List` (needs the contents copied in); its `parse-array` installs
    /// an *empty* buffer into `@result` and only then pushes onto the buffer
    /// (needs the re-point, or every element would land somewhere nothing
    /// reads).
    ///
    /// `true` when this was such a bind and it has been handled.
    pub(crate) fn nqp_bind_container_storage(
        attr_key: &str,
        container: &Value,
        storage: &Value,
    ) -> bool {
        if !matches!(attr_key, "reified" | "storage") {
            return false;
        }
        match container.view() {
            ValueView::Array(items, _) => {
                // A buffer fresh from `nqp::create(IterationBuffer)` has no
                // storage yet (`nqp_backing_array`'s vivify case), so there is
                // nothing to copy in: the container is emptied and the buffer
                // re-pointed at it. That is exactly what vivifying an empty
                // store, copying it and re-pointing would leave behind, without
                // allocating the store only to drop it again. JSON::Fast's
                // `parse-array` does this once per array it decodes.
                if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = storage.view()
                    && class_name == crate::sym!("IterationBuffer")
                    && !attributes
                        .as_map()
                        .contains_key(iteration_buffer_items_key())
                {
                    // SAFETY: as below -- a plain element replacement with no
                    // other borrow into the node live across it.
                    let data = unsafe { crate::value::gc_contents_mut(&items) };
                    *data.items_mut() = Vec::new();
                    data.reified = crate::value::ReifiedKind::IterationBuffer;
                    attributes.insert(iteration_buffer_items_key(), container.clone());
                    return true;
                }
                let Some(elems) = Self::nqp_elems_of(storage) else {
                    return false;
                };
                // SAFETY: audited aliased in-place container write (see
                // value::aliased_mut) — a plain element replacement with no
                // other borrow into the node live across it.
                let data = unsafe { crate::value::gc_contents_mut(&items) };
                *data.items_mut() = elems;
                // The node is now the storage that was bound: it reads as that
                // storage's type, whatever wraps it (ADR-12700 §3.2).
                if let Some(kind) = Self::bound_storage_reified_kind(storage) {
                    data.reified = kind;
                }
                repoint_backing_array(storage, container);
                true
            }
            ValueView::Hash(hash) => {
                let ValueView::Hash(src) = storage.view() else {
                    return false;
                };
                if crate::gc::Gc::ptr_eq(&hash, &src) {
                    // Already one store (the `'$!storage'` read handed the
                    // hash itself back) — nothing to install.
                    return true;
                }
                let entries: Vec<(String, Value)> =
                    src.iter().map(|(k, v)| (k.clone(), v.clone())).collect();
                // SAFETY: audited aliased in-place container write (see
                // value::aliased_mut); no borrow into the hash is live.
                let data = unsafe { crate::value::gc_contents_mut(&hash) };
                for (k, v) in entries {
                    data.map.insert(k, v);
                }
                // A capture's `%!hash` installed here follows the map's node.
                Interpreter::capture_hash_follow_bind(storage, container);
                true
            }
            // An `is List` / `is Array` subclass instance keeps its elements in
            // the reserved backing array, which `.elems` and indexing read; a
            // `'$!reified'` bind has to land there (Hash2Class::List, #15138).
            ValueView::Instance { attributes, .. }
                if attributes.as_map().contains_key(crate::symbol::wk::array_storage()) =>
            {
                let Some(elems) = Self::nqp_elems_of(storage) else {
                    return false;
                };
                let kind = match attributes.as_map().get(crate::symbol::wk::array_storage()) {
                    Some(old) => match old.view() {
                        ValueView::Array(_, kind) => Some(kind),
                        _ => None,
                    },
                    None => None,
                };
                let fresh = match kind {
                    Some(kind) => Value::array_with_kind(crate::gc::Gc::new(elems.into()), kind),
                    None => Value::real_array(elems),
                };
                attributes.bind_attr_through("__mutsu_array_storage", fresh);
                true
            }
            ValueView::Instance { attributes, .. }
                if attributes.as_map().contains_key(crate::symbol::wk::hash_storage()) =>
            {
                let ValueView::Hash(_) = storage.view() else {
                    return false;
                };
                // `nqp::create` allocates the typed instance without running
                // its constructor. Installing `'$!storage'` must therefore
                // replace the reserved backing value directly, just as the
                // ordinary Map/Hash wrapper path installs into its store.
                attributes.bind_attr_through("__mutsu_hash_storage", storage.clone());
                true
            }
            _ => false,
        }
    }

    /// `nqp::splice($target, $source, $offset, $count)` over an ELEMENT store
    /// rather than a Buf's bytes. `None` when the target has no element store,
    /// leaving the byte path in `nqp_ops.rs` to answer.
    ///
    /// nqp code escapes text by splicing one native int list into another
    /// (`JSON::Fast`'s `str-escape` replaces a quote codepoint with the two
    /// codepoints `\` `"`), which the byte path cannot express.
    pub(crate) fn nqp_splice_elems(
        op: &str,
        target: &Value,
        source: &Value,
        offset: usize,
        count: usize,
    ) -> Option<Result<Value, RuntimeError>> {
        if with_uni_codes(target, |_| ()).is_none() {
            nqp_backing_array(target)?;
        }
        let Some(src) = Self::nqp_elems_of(source) else {
            return Some(Err(RuntimeError::new(format!(
                "nqp::{op}: expected a list source, got {}",
                crate::runtime::value_type_name(source)
            ))));
        };
        Some(
            Self::nqp_with_elems_mut(op, target, |elems| {
                if elems.len() < offset {
                    elems.resize(offset, Value::int(0));
                }
                let upper = (offset + count).min(elems.len());
                elems.splice(offset..upper, src);
            })
            .map(|()| target.clone()),
        )
    }

    /// `nqp::slice($list, $start, $end)` of an element store (a list, an
    /// `IterationBuffer`): a new store of the same kind holding elements
    /// `$start ..= $end`. As in MoarVM, a negative index counts from the end,
    /// and a range that is empty or reaches outside the store is an error.
    /// `None` for anything that is not an element store (a Buf slices bytes).
    // Cost: O(n), n = elements of the source (the same-kind copy is made by
    // `nqp::clone`, then cut down to the slice).
    pub(crate) fn nqp_slice_elems(
        &mut self,
        source: &Value,
        start: i64,
        end: i64,
    ) -> Option<Result<Value, RuntimeError>> {
        if with_uni_codes(source, |_| ()).is_none() {
            nqp_backing_array(source)?;
        }
        let elems = Self::nqp_elems_of(source)?;
        let len = elems.len() as i64;
        let start = if start < 0 { start + len } else { start };
        let end = if end < 0 { end + len } else { end };
        if start < 0 || end < start || start >= len || end >= len {
            return Some(Err(RuntimeError::new(
                "MVMArray: Slice index out of bounds",
            )));
        }
        let kept: Vec<Value> = elems[start as usize..=end as usize].to_vec();
        let copy = match self.call_nqp_op_str("clone", std::slice::from_ref(source))? {
            Ok(copy) => copy,
            Err(e) => return Some(Err(e)),
        };
        Some(Self::nqp_with_elems_mut("slice", &copy, |e| *e = kept).map(|()| copy))
    }

    /// Try an untyped list/hash `nqp::` op. `None` means "not an op this table
    /// knows" — the caller then raises the loud unsupported-op error.
    pub(crate) fn call_nqp_op_list(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        Some(match op {
            // nqp::push($list, $value): append one element, untyped, and
            // hand back the VALUE just pushed (not the list) -- same
            // contract as the typed twins (`push_s`/`push_i`/`push_n`, in
            // `nqp_ops_text.rs`), which nqp code chains off directly (e.g.
            // `nqp::add_i(nqp::push_i(@positions,$pos),$move)`).
            // Cost: O(1) amortized (a Buf encodes just the new element, in place).
            "push" => {
                let target = args.first().cloned().unwrap_or(Value::NIL);
                let val = args.get(1).cloned().unwrap_or(Value::NIL);
                crate::runtime::nqp_ops_text::push_elem(op, &target, val)
            }
            // nqp::pop($list) and its typed twins: remove and return the LAST
            // element. An empty list yields the type's zero rather than an
            // error, matching how `atpos_*` answers out of range.
            // Cost: O(1) (a Buf drops its last element in place); pop_s O(n), n = chars of
            // the popped element (copied).
            "pop" | "pop_s" | "pop_i" | "pop_n" => {
                let target = args.first().cloned().unwrap_or(Value::NIL);
                if let Some((_, attrs)) = value_buf::buf_target(&target)
                    && let Some(elem) = value_buf::pop_buf_elem(&attrs)
                {
                    return Some(Ok(coerce_like(op, elem)));
                }
                if let Some(code) = with_uni_codes_mut(&target, |codes| codes.pop()) {
                    return Some(Ok(coerce_like(op, code.map(uni_code_value))));
                }
                match Self::nqp_with_elems_mut(op, &target, |elems| elems.pop()) {
                    Ok(elem) => Ok(coerce_like(op, elem)),
                    Err(e) => Err(e),
                }
            }
            // nqp::shift($list) and its typed twins: remove and return the
            // FIRST element. `JSON::Fast`'s string scanner drives its whole
            // `Uni` of codepoints this way.
            // Cost: O(1) amortized on a list (ArrayData's head offset, #9121) and on a Buf
            // (BufBytes' head offset, #9191).
            "shift" | "shift_s" | "shift_i" | "shift_n" => {
                Self::nqp_shift(op, &args.first().cloned().unwrap_or(Value::NIL))
            }
            // nqp::bindpos($list, $i, $value): store at an index, untyped,
            // growing the list when the index is past the end. nqp code builds
            // sparse lookup tables this way — `JSON::Fast` indexes one by
            // codepoint to decode a hex digit — so the gaps have to read back
            // as something falsy, which is what `Value::NIL` gives.
            // Cost: O(1) amortized; O(i - e) when growing, i = index, e = elements.
            "bindpos" => {
                let target = args.first().cloned().unwrap_or(Value::NIL);
                let val = args.get(2).cloned().unwrap_or(Value::NIL);
                if self.carray_bind_before_start(&target, iarg(args, 1)) {
                    return Some(Ok(val));
                }
                if let Some(attrs) = crate::runtime::carray_ref::ref_attrs(&target) {
                    return Some(self.carray_ref_bind(&attrs, iarg(args, 1), val));
                }
                crate::runtime::nqp_backing::bind_elem(op, &target, iarg(args, 1), val, Value::NIL)
            }
            // nqp::chr($codepoint): the one-character string for a codepoint.
            // Lower level than Raku's `chr` (no `Cool` coercion), but it
            // rejects a non-scalar value the same way, because there is no
            // string that could hold one.
            // Cost: O(1).
            "chr" => {
                let cp = iarg(args, 0);
                if crate::builtins::str_prim::codepoint::is_surrogate(cp) {
                    return Some(Err(crate::builtins::str_prim::codepoint::surrogate_error(cp)));
                }
                match u32::try_from(cp).ok().and_then(char::from_u32) {
                    Some(c) => {
                        // A literal U+10FFFD is escaped (ADR-17800).
                        let mut s = String::with_capacity(8);
                        crate::grapheme_break::push_codepoint(&mut s, c);
                        Ok(Value::str(s))
                    }
                    None => Err(RuntimeError::new(format!(
                        "nqp::chr: {cp} is not a valid Unicode codepoint"
                    ))),
                }
            }
            // nqp::hash('k', $v, ...): a fresh VM hash from alternating
            // key/value arguments — the associative twin of `nqp::list`. An
            // odd trailing argument binds to Nil, as nqp does.
            // Cost: O(a + c), a = arguments, c = total chars of the keys.
            "hash" => {
                let mut map = ValueMap::default();
                for pair in args.chunks(2) {
                    let key = pair[0].to_string_value();
                    let val = pair.get(1).cloned().unwrap_or(Value::NIL);
                    map.insert(key, val);
                }
                Ok(Value::vm_hash(map))
            }
            // nqp::p6scalarwithvalue($descriptor, $value): rakudo wraps a
            // value in a fresh `Scalar` carrying a container descriptor, which
            // is how an nqp-built Array/Hash gets assignable elements. mutsu's
            // containers store values directly and hand out an element
            // container on demand (ADR-0036/ADR-0045), so there is no
            // pre-wrapped Scalar to build and the descriptor is ignored.
            //
            // What the wrapping still has to reproduce is **itemization**: a
            // value bound in through raw `nqp::bindkey` never reaches the
            // store-side hook that itemizes an ordinary `%h<k> = [1,2]`, so
            // returning the bare value lost it. `JSON::Fast`'s `parse-obj`
            // builds every decoded object exactly that way, which made
            // `from-json('{"a":[1,2]}')<a>.raku` answer `[1, 2]` where rakudo
            // (running the same module) answers `$[1, 2]`.
            //
            // Which values itemize is measured against rakudo, not assumed:
            // `Array`, `Hash`, `Seq` and `List` do; `Range`, `Pair`, `Bool`,
            // `Int`, `Str` and a type object do not. That is narrower than
            // `Value::itemize_for_element_store`, which also itemizes every
            // `Range` variant — right for its own call sites, wrong here.
            // Cost: O(1).
            "p6scalarwithvalue" => Ok(nqp_p6scalarwithvalue(
                args.get(1).cloned().unwrap_or(Value::NIL),
            )),
            // nqp::p6bindattrinvres($obj, Type, '$!attr', $value): bind the
            // attribute and return the INVOCANT rather than the value, so a
            // mutating method stays chainable. The standard way nqp code
            // hands back a freshly populated object.
            // Cost: O(1); O(e) for a $!reified/$!storage bind of a non-raw
            // value, e = elements copied (a raw VMArray/VMHash is adopted, O(1)).
            // MoarVM: O(1) -- see #9134.
            "p6bindattrinvres" => {
                let obj = args.first().cloned().unwrap_or(Value::NIL);
                let attr = args
                    .get(2)
                    .map(|v| v.string_value_cow())
                    .unwrap_or_default();
                let val = args.get(3).cloned().unwrap_or(Value::NIL);
                if let Some(done) = self.nqp_code_do_attr(&obj, &attr, Some(&val)) {
                    return Some(done.map(|_| obj));
                }
                if let Some(adopted) = Self::adopt_raw_storage(&obj, &attr, &val)
                    .or_else(|| Self::capture_with_storage(&obj, &attr, &val))
                {
                    return Some(Ok(adopted));
                }
                match Self::nqp_bindattr_value(op, &obj, &attr, val) {
                    Ok(()) => Ok(obj),
                    Err(e) => Err(e),
                }
            }

            // `existspos` + multi-dim ops (nqp_ops_multidim.rs), then native.
            _ => return self.call_nqp_op_multidim(op, args),
        })
    }
}

/// Coerce a popped/shifted element to the flavour the op name asks for. A
/// missing element (empty list) reads as the zero of that flavour.
fn coerce_like(op: &str, elem: Option<Value>) -> Value {
    match op.rsplit_once('_').map(|(_, t)| t) {
        Some("s") => Value::str(elem.map(|v| v.to_string_value()).unwrap_or_default()),
        Some("i") => Value::int(elem.as_ref().map(crate::runtime::to_int).unwrap_or(0)),
        Some("n") => Value::num(elem.as_ref().map(|v| v.to_f64()).unwrap_or(0.0)),
        _ => elem.unwrap_or(Value::NIL),
    }
}

/// `nqp::p6scalarwithvalue($descriptor, $value)`: `value` as an element
/// container holds it. An aggregate is itemized; a Bool is not itemized but
/// it is still container-held: a raw one in a Hash renders as the shorthand
/// Pair (`:a`/`:!a`), a contained one as `:a(Bool::False)`, and rakudo's
/// JSON::Fast object holds Scalars. The descriptor is not consulted. The one
/// body of the op, for the `nqp::` table and TRIR's typed form alike.
// Cost: O(1).
pub(crate) fn nqp_p6scalarwithvalue(value: Value) -> Value {
    let value = crate::runtime::types::unwrap_varref_value(value);
    match value.view() {
        ValueView::Array(..) | ValueView::Hash(_) | ValueView::Seq(_) => value.item(),
        ValueView::Bool(_) => Value::scalar(value),
        _ => value,
    }
}
