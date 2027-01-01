//! The index list of a slice whose subscript is an infinite sequence
//! (`@a[0, 2 ... *]`, `@a[1..*]` as a sequence LazyList).
//!
//! A lazy index stops at the first index past the end of the array, so a
//! slice only needs the indices up to that one. An infinite sequence cannot be
//! strictly forced (#10846), so it is pulled in growing chunks until the
//! out-of-range index has been seen.

use super::*;

/// Whether `index` is a slice subscript whose indices are not read yet: a lazy
/// list (`lazy 0..1`), an array of one (`my @i = lazy 0..1`), or a list with
/// such a one among its items. An itemized one is a single subscript.
// Cost: O(1) for one index; O(k) for a list, k = its items.
pub(crate) fn is_unread_index(index: &Value) -> bool {
    match index.view() {
        ValueView::LazyList(list) => list.is_lazy_now(),
        ValueView::Array(items, kind) if !kind.is_itemized() => {
            items.is_lazy() || items.iter().any(is_unread_index)
        }
        ValueView::ContainerRef(cell) => is_unread_index(&cell.load()),
        _ => false,
    }
}

/// Whether every unread part of the subscript `index` is a lazy list of its
/// own, and no array that holds one.
// Cost: as `is_unread_index`.
fn is_lazy_list_index(index: &Value) -> bool {
    match index.view() {
        ValueView::Array(items, _) => {
            !items.is_lazy()
                && items
                    .iter()
                    .all(|i| !is_unread_index(i) || is_lazy_list_index(i))
        }
        ValueView::LazyList(_) => true,
        _ => false,
    }
}

/// Whether the items of `value` never end.
// Cost: O(p), p = stages of its source.
fn is_endless(value: &Value) -> bool {
    match value.view() {
        ValueView::LazyList(list) => list.has_infinite_generator(),
        ValueView::Array(..) => value
            .read_lazy_tail(|_, tail| is_endless(&tail.source))
            .unwrap_or(false),
        _ => value.is_range() && crate::builtins::is_infinite_range(value),
    }
}

impl Interpreter {
    /// The unread slice subscript `index` as the List of the indices that it
    /// names in `target`. It is read one index at a time, up to the first one
    /// that names no element, as rakudo does; `whole` (a bind, a key subscript)
    /// reads all of it. An index that never ends, for a target that does not
    /// either, is returned as it is.
    // Cost: O(k), k = indices read, plus what producing them costs.
    pub(crate) fn lazy_index_within(
        &mut self,
        index: Value,
        target: &Value,
        whole: bool,
    ) -> Result<Value, RuntimeError> {
        self.lazy_index_until(index, target, whole, &mut None)
    }

    /// [`Self::lazy_index_within`] for a read of the elements, which a
    /// dimension of `target` refuses behind its end: that index is among them.
    // Cost: as `lazy_index_within`.
    pub(super) fn lazy_index_to_read(
        &mut self,
        index: Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        let mut stopped_at = None;
        let read = self.lazy_index_until(index, target, false, &mut stopped_at)?;
        let target = target.deref_container();
        let (Some(last), ValueView::Array(_, kind), Some(items)) =
            (stopped_at, target.view(), read.as_list_items())
        else {
            return Ok(read);
        };
        let at = crate::vm::vm_var_multidim_helpers::index_to_usize(&last);
        let len = crate::vm::vm_slice_index_tree::array_len(&target);
        if !kind.is_shaped() || at < len {
            return Ok(read);
        }
        Ok(index_list(items.iter().cloned().chain([last]).collect()))
    }

    /// [`Self::lazy_index_within`], which leaves the index that names no
    /// element in `stopped_at`.
    // Cost: as there.
    fn lazy_index_until(
        &mut self,
        index: Value,
        target: &Value,
        whole: bool,
        stopped_at: &mut Option<Value>,
    ) -> Result<Value, RuntimeError> {
        let index = index.deref_container();
        let target = target.deref_container();
        let target = target.descalarize();
        if let ValueView::Array(items, _) = index.view()
            && !items.is_lazy()
        {
            // A bind reads all of a lazy list, but not of one that stands
            // among other indices: `@a[1, (lazy 3, 4, 5)] := ...`.
            let whole = whole && !matches!(target.view(), ValueView::Array(..));
            let mut read = Vec::with_capacity(items.len());
            for item in items.iter().cloned() {
                read.push(if is_unread_index(&item) {
                    self.lazy_index_within(item, target, whole)?
                } else {
                    // The reading of `target` up to its index waited for the
                    // lazy lists beside it.
                    if !whole {
                        self.reify_array_for_index(target, &item)?;
                    }
                    item
                });
            }
            return Ok(index_list(read));
        }
        if is_endless(&index) && (whole || is_endless(target)) {
            return Ok(index);
        }
        let mut read = Vec::new();
        while let Some(item) = self.unread_index_item(&index, read.len())? {
            let item = match item.view() {
                ValueView::Sub(code) if !whole => {
                    let len = match crate::vm::vm_slice_index_tree::array_len(target) {
                        Some(len) => len as i64,
                        None => self.elems_for_index_code(target)?,
                    };
                    self.call_subscript_code_checked(&code, len)?
                }
                _ => item,
            };
            if !whole && !self.index_names_element(target, &item)? {
                *stopped_at = Some(item);
                break;
            }
            read.push(item);
        }
        Ok(index_list(read))
    }

    /// The number of elements that a `*-1` of an unread subscript counts in
    /// `target`, which is no Array. One that never ends refuses to count.
    // Cost: the target's own `.elems`; O(n) to read a Seq, n = its elements.
    fn elems_for_index_code(&mut self, target: &Value) -> Result<i64, RuntimeError> {
        if let ValueView::Seq(_) = target.view() {
            self.reify_map_grep_seq(target)?;
            if let ValueView::Seq(body) = target.view() {
                let body = std::sync::Arc::clone(&body);
                self.reify_seq_body_prefix(&body, usize::MAX)?;
                return Ok(body.len() as i64);
            }
        }
        if let Some(elems) = self.try_sequence_role_delegate(target, crate::sym!("elems"), &[]) {
            return Ok(crate::runtime::to_int(&elems?));
        }
        let elems = self.try_compiled_method_or_interpret(target.clone(), "elems", Vec::new())?;
        crate::vm::vm_var_ops::throw_if_failure(&elems)?;
        Ok(crate::runtime::to_int(&elems))
    }

    /// Reads `target`, whose elements the unread index on top of the stack is
    /// about to bind, as far as that index reaches.
    // Cost: O(1) for an array without a lazy tail; else as `lazy_index_within`
    // and `reify_array_to`.
    pub(crate) fn reify_for_lazy_bind(&mut self, target: &Value) -> Result<(), RuntimeError> {
        let target = target.deref_container();
        if !super::has_lazy_tail(&target) {
            return Ok(());
        }
        let Some(index) = self.stack.last().cloned() else {
            return Ok(());
        };
        let read = self.lazy_index_within(index, &target, true)?;
        self.reify_array_for_index(&target, &read)
    }

    /// Item `at` of the unread subscript `index`, or `None` behind its end.
    // Cost: O(1), plus what producing the item costs.
    fn unread_index_item(
        &mut self,
        index: &Value,
        at: usize,
    ) -> Result<Option<Value>, RuntimeError> {
        if let ValueView::LazyList(list) = index.view() {
            return Ok(self.lazy_source_window(&list, at, at + 1)?.pop());
        }
        self.reify_array_to(index, at + 1)?;
        let ValueView::Array(items, _) = index.view() else {
            return Ok(None);
        };
        let _read = crate::value::container_lock::ContainerStructGuard::acquire_for(None, index);
        Ok(items.get(at).map(Value::deref_container))
    }

    /// Whether `item` of a lazy subscript names an element of `target`. A list
    /// among the items is a level of its own, which always goes on.
    // Cost: O(1), or one run of the target's own `EXISTS-POS`.
    fn index_names_element(&mut self, target: &Value, item: &Value) -> Result<bool, RuntimeError> {
        if matches!(
            item.view(),
            ValueView::Array(..) | ValueView::LazyList(_) | ValueView::Seq(_) | ValueView::Slip(_)
        ) || item.is_range()
        {
            return Ok(true);
        }
        let Some(at) = crate::vm::vm_var_multidim_helpers::index_to_usize(item) else {
            return Ok(false);
        };
        match target.view() {
            ValueView::Array(items, kind) => {
                if items.is_lazy() {
                    self.reify_array_to(target, at.saturating_add(1))?;
                }
                let _read =
                    crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
                Ok(at < items.len() && !(kind.is_real_array() && items.hole_at(at)))
            }
            ValueView::Nil | ValueView::Package(_) => Ok(false),
            // One that is not read yet produces what the index asks for.
            ValueView::Seq(_) => {
                self.reify_map_grep_seq(target)?;
                let ValueView::Seq(body) = target.view() else {
                    return Ok(false);
                };
                let body = std::sync::Arc::clone(&body);
                self.reify_seq_body_prefix(&body, at.saturating_add(1))?;
                Ok(body.get(at).is_some())
            }
            ValueView::Slip(_) => Ok(target.as_list_items().is_some_and(|items| at < items.len())),
            _ if target.is_range() => match target.as_list_items() {
                _ if crate::builtins::is_infinite_range(target) => Ok(true),
                Some(items) => Ok(at < items.len()),
                None => Ok(at < crate::runtime::utils::value_to_list(target).len()),
            },
            ValueView::LazyList(list) => {
                Ok(!self.lazy_source_window(&list, at, at + 1)?.is_empty())
            }
            _ => self.call_exists_pos(
                target,
                Value::int(at as i64),
                crate::opcode::SubscriptKind::Positional,
            ),
        }
    }

    /// [`Self::lazy_index_within`] for the subscript on top of the stack.
    /// Answers whether it was unread and names nothing.
    // Cost: O(1) unless it is unread; then as there.
    pub(crate) fn lazy_index_on_top(
        &mut self,
        target: impl FnOnce(&Self) -> Value,
        whole: bool,
    ) -> Result<bool, RuntimeError> {
        if !self.stack.last().is_some_and(is_unread_index) {
            return Ok(false);
        }
        let target = target(self);
        let index = self.stack.pop().unwrap_or(Value::NIL);
        let index = self.lazy_index_within(index, &target, whole)?;
        if whole {
            self.reify_array_for_index(&target, &index)?;
        }
        let nothing = names_nothing(&index);
        self.stack.push(index);
        Ok(nothing)
    }

    /// Whether the store on top of the stack binds elements of the array
    /// `target` through lazy lists, which its own lane reads: it answers each
    /// value as it was bound, also for an index that comes twice.
    // Cost: O(1) for an index that is read; else as `is_unread_index`.
    pub(crate) fn binds_through_lazy_lists(&self, target: impl FnOnce(&Self) -> Value) -> bool {
        let [.., value, index] = self.stack.as_slice() else {
            return false;
        };
        is_unread_index(index)
            && Self::is_bind_index_value(value)
            && is_lazy_list_index(index)
            && matches!(target(self).deref_container().view(), ValueView::Array(..))
    }

    /// Ends a store whose lazy subscript names nothing: its `operands` on top
    /// of the stack become the empty list of what it stored, and a variable
    /// that holds nothing yet gets no container.
    // Cost: O(1).
    pub(crate) fn finish_store_of_nothing(&mut self, operands: usize) {
        let below = self.stack.len().saturating_sub(operands);
        self.stack.truncate(below);
        self.stack.push(index_list(Vec::new()));
    }

    /// Reads the unread subscripts among the last `positional.len()` values of
    /// the stack, those of a store into a nested element: the first one, which
    /// `root` is indexed with, is on top. Answers whether the last one was
    /// unread and names nothing.
    // Cost: O(d) when none is unread, d = subscripts; else one read of each
    // level, plus as `lazy_index_within`.
    pub(crate) fn lazy_store_path(
        &mut self,
        root: impl FnOnce(&Self) -> Value,
        positional: &[bool],
    ) -> Result<bool, RuntimeError> {
        let depth = positional.len();
        let Some(first) = self.stack.len().checked_sub(depth) else {
            return Ok(false);
        };
        if !self.stack[first..].iter().any(is_unread_index) {
            return Ok(false);
        }
        let mut level = root(self);
        let mut nothing = false;
        for (at, &positional) in positional.iter().enumerate() {
            let place = first + depth - 1 - at;
            let mut key = self.stack[place].clone();
            if is_unread_index(&key) {
                key = self.lazy_index_within(key, &level, !positional)?;
                self.stack[place] = key.clone();
                nothing = at + 1 == depth && names_nothing(&key);
            }
            if at + 1 < depth {
                self.stack.push(level);
                self.stack.push(key);
                self.exec_index_op_with_positional(positional)?;
                level = self.stack.pop().unwrap_or(Value::NIL);
            }
        }
        Ok(nothing)
    }

    /// The leading indices of the infinite sequence `index` that a slice of an
    /// array of `len` elements reads: everything up to and including the first
    /// index `>= len` (the slice loop stops there). `None` when `index` is not
    /// an infinite sequence.
    ///
    /// Cost: O(p), p = indices up to the first out-of-range one. An index
    /// sequence that never leaves the array (`0 xx *`-shaped) does not
    /// terminate, as in Rakudo.
    pub(super) fn lazy_index_prefix_within(
        &mut self,
        index: &LazyList,
        len: usize,
    ) -> Option<Result<Vec<Value>, RuntimeError>> {
        index.sequence_spec.as_ref()?;
        let mut want = len.saturating_add(1).max(16);
        let mut seen = 0;
        loop {
            let items = match self.force_lazy_list_vm_n(index, want) {
                Ok(items) => items,
                Err(e) => return Some(Err(e)),
            };
            if let Some(p) = items[seen..].iter().position(|v| {
                crate::vm::vm_var_multidim_helpers::index_to_usize(v).is_none_or(|i| i >= len)
            }) {
                let mut items = items;
                items.truncate(seen + p + 1);
                return Some(Ok(items));
            }
            seen = items.len();
            want = want.saturating_mul(2);
        }
    }
}

/// The List of the indices `items`.
// Cost: O(1).
fn index_list(items: Vec<Value>) -> Value {
    Value::array_with_kind(Value::array_arc(items), crate::value::ArrayKind::List)
}

/// Whether the read subscript `index` is a list without indices.
// Cost: O(1).
fn names_nothing(index: &Value) -> bool {
    matches!(index.view(), ValueView::Array(items, _) if items.is_empty())
}
