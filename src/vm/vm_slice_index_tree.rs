//! The indices a positional subscript with an adverb names (#23509).
//!
//! `@a[0, *-1, *]:exists` and its kin answer per index, so every `*`, `*-1`
//! and endless range is counted against the array before the first element is
//! asked about, or deleted. A list inside the list stays a level of its own.
use super::*;

impl Interpreter {
    /// `index` with each `*-1` run, and each `*`, endless range and lazy list
    /// counted out, for the elements of the Array `target`. A lazy list stops
    /// at the first element that is not there. An index without any of them,
    /// and any index when `target` is no Array, is returned as is.
    // Cost: O(k), k = indices named; plus one run of each code index.
    pub(crate) fn resolved_slice_index(
        &mut self,
        index: Value,
        target: &Value,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Array(elements, ..) = target.view() else {
            return Ok(index);
        };
        let len = elements.len();
        if let Some(indices) = crate::runtime::utils::expand_unbounded_range_dim(&index, len) {
            return Ok(Value::array(indices));
        }
        match index.view() {
            ValueView::Sub(code) => self.call_subscript_code_checked(&code, len as i64),
            ValueView::LazyList(list) if list.is_lazy_now() => {
                let mut there = self.force_lazy_list_vm_n(&list, len)?;
                let missing = there.iter().position(|item| {
                    usize::try_from(crate::runtime::to_int(item))
                        .map_or(true, |i| i >= len || elements.hole_at(i))
                });
                there.truncate(missing.unwrap_or(there.len()));
                Ok(Value::array(there))
            }
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                let counted = |item: &Value| {
                    matches!(
                        item.view(),
                        ValueView::Sub(_)
                            | ValueView::Whatever
                            | ValueView::LazyList(_)
                            | ValueView::Array(..)
                    ) || item.is_range()
                };
                if !items.iter().any(counted) {
                    return Ok(index.clone());
                }
                let mut resolved = Vec::with_capacity(items.len());
                for item in items.iter().cloned() {
                    resolved.push(if matches!(item.view(), ValueView::Whatever) {
                        Value::array((0..len as i64).map(Value::int).collect())
                    } else {
                        self.resolved_slice_index(item, target)?
                    });
                }
                Ok(Value::array(resolved))
            }
            _ => Ok(index.clone()),
        }
    }
}
