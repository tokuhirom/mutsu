//! Slice stores through a method accessor: `$obj.h{@keys} = @values`.
use super::*;
use crate::value::ValueView;

impl Interpreter {
    /// `$obj.method[index] = value`, where the index may be no `Int`: the
    /// index is converted to the one it names (`$p.a["1.5"]` is `$p.a[1]`),
    /// then stored as [`Self::builtin_index_assign_method_lvalue`] does.
    // Cost: as that function, plus O(k), k = indices of a slice.
    pub(super) fn builtin_index_assign_method_pos_lvalue(
        &mut self,
        mut args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        use crate::vm::vm_positional_index_key::{positional_indices_as_int, positional_store_index};
        if let Some(crate::lvalue_call_values::ValueLvalueCall::IndexAssignMethod(call)) =
            crate::lvalue_call_values::classify_values(
                crate::lvalue_call::INDEX_ASSIGN_METHOD_POS,
                &args,
            )
        {
            let at = call.index_pos;
            let index = call.index.unwrap_varref().deref_container();
            // One that is not read yet is converted once it is
            // (`store_under_accessor`).
            args[at] = if crate::vm::vm_lazy_index_prefix::is_unread_index(&index) {
                index
            } else {
                positional_indices_as_int(positional_store_index(index)?)
            };
        }
        self.builtin_index_assign_method_lvalue(&args, true)
    }

    /// `index` resolved against the elements of the Array `container`: `*-1`
    /// is the last one's, `*` and `1..*` are lists of indices. Any other
    /// index, and one into a container that is no Array, passes unchanged.
    /// The indices of a list become one flat list (`(1..2, 4)`, `(0, 2..*)`).
    // Cost: O(1), O(k) for a list of k indices, O(n) for `*` or an open Range,
    // n = elements of `container`.
    pub(super) fn length_relative_store_index(&mut self, index: Value, container: &Value) -> Value {
        if index.is_array_view_value() {
            return crate::vm::vm_positional_index_key::flat_store_indices(
                index,
                Some(container),
                std::iter::empty(),
            );
        }
        let relative = matches!(index.view(), ValueView::Sub(_) | ValueView::Whatever)
            || crate::runtime::utils::subscript_range_end_unbounded(&index);
        if !relative {
            return index;
        }
        let container = container.deref_container();
        let container = container.descalarize();
        if !matches!(container.view(), ValueView::Array(..)) {
            return index;
        }
        self.resolve_whatever_index_for_target(index, Some(container))
    }

    /// `$obj.method{k1, k2} = v1, v2`: a slice store through an accessor is one
    /// element store per key, zipped with the RHS list. A key past the end of
    /// the RHS stores `Nil`, which the element store turns into the container's
    /// default (`Any`, or its `is default`). The value is the List of stored
    /// values, as in rakudo (`($c.h<a b> = 1, 2).raku` is `(1, 2)`).
    ///
    /// `args` is the builtin's own argument vector; each key re-enters the
    /// single-element path with `args[index_pos]` / `args[index_pos + 1]`
    /// replaced, so typed/object hashes, `is default`, Proxy accessors and the
    /// setter write-back all behave exactly as for `$obj.method{k} = v`.
    // Cost: O(k * s), k = slice keys, s = one accessor element store.
    pub(super) fn index_assign_method_lvalue_slice(
        &mut self,
        args: &[Value],
        index_pos: usize,
        keys: Vec<Value>,
        (positional, container): (bool, bool),
    ) -> Result<Value, RuntimeError> {
        // The RHS of a slice store is a list assignment, so even an itemized
        // Array flattens (`$c.h<p q> = $x` with `my $x = [1, 2]` stores 1 and
        // 2), matching the named-variable slice store.
        let rhs = &args[index_pos + 1];
        let values = self.slice_source_values(rhs, keys.len())?;
        let mut element_args = args.to_vec();
        let mut stored = Vec::with_capacity(keys.len());
        for (i, key) in keys.into_iter().enumerate() {
            element_args[index_pos] = key;
            element_args[index_pos + 1] = values.get(i).cloned().unwrap_or(Value::NIL);
            // A positional slice asks `AT-POS` for each element.
            self.dispatch.writes_element_container = container || positional;
            stored.push(self.builtin_index_assign_method_lvalue(&element_args, positional)?);
        }
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(stored)),
            crate::value::ArrayKind::List,
        ))
    }
}

/// The keys of a SLICE subscript given to `__mutsu_index_assign_method_lvalue`,
/// or `None` when the subscript names a single element.
///
/// Only a non-itemized list slices. An itemized one (`$c.h{$k}` with
/// `my $k = [1, 2]`, or a `$_` bound to an element of an array of arrays)
/// is ONE subscript: a hash keys it by its `.Str` (`"1 2"`), exactly as the
/// named-variable store does (`%h{$k} = v`). A `[i;j]` multi-dim subscript
/// never reaches the accessor builtin -- the compiler lowers it to
/// `MultiDimIndexAssignGeneric` -- so a list index here is never a
/// coordinate tuple.
// Cost: O(k), k = slice keys (the elements of a finite Range subscript).
pub(super) fn method_lvalue_slice_keys(index: &Value) -> Option<Vec<Value>> {
    match index.view() {
        ValueView::Array(items, kind)
            if !kind.is_itemized() && !matches!(kind, crate::value::ArrayKind::Lazy) =>
        {
            Some(items.to_vec())
        }
        ValueView::Seq(items) => Some(items.to_vec()),
        ValueView::Slip(items) => Some(items.to_vec()),
        // A finite Range subscript (`$c.a[0..2]`) slices its elements; an
        // open-ended one (`0..*`) is left to the element path.
        ValueView::Range(_, end)
        | ValueView::RangeExcl(_, end)
        | ValueView::RangeExclStart(_, end)
        | ValueView::RangeExclBoth(_, end)
            if end != i64::MAX =>
        {
            Some(crate::runtime::utils::value_to_list(index))
        }
        _ => None,
    }
}
