//! The arguments of a light closure call that has a `|slip` among them.

use super::*;

/// The positional arguments a call's `|slip`s spread into.
pub(super) enum SpreadArgs {
    /// `f(|@a)`: the slip's own items.
    Slip(std::sync::Arc<Vec<Value>>),
    Items(Vec<Value>),
}

impl SpreadArgs {
    /// Spread `args`, the arguments of a call with a `|slip`. `None` when one
    /// of them is a named argument (a Pair the slip marked as one).
    ///
    /// A slipped slice carries its elements' own cells for an `is rw`
    /// parameter (#19780). Readonly binds take the values; the light call
    /// declines an `is rw` / `is raw` parameter, so the general call binds it
    /// to the cell.
    // Cost: O(n), n = arguments after spreading.
    pub(super) fn of(
        code: &CompiledCode,
        arg_sources_idx: Option<u32>,
        args: &[Value],
    ) -> Option<Self> {
        let is_pair =
            |a: &Value| matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..));
        // The only argument of a call with a slip is the slip.
        if let [only] = args
            && let ValueView::Slip(crate::value::SlipItems::Owned(items)) = only.view()
            && !items.iter().any(Value::is_container_ref)
        {
            if items.iter().any(is_pair) {
                return None;
            }
            return Some(Self::Slip(std::sync::Arc::clone(&items)));
        }
        let items: Vec<Value> =
            crate::vm::vm_call_helpers::spread_slip_args(code, arg_sources_idx, args)
                .into_iter()
                .map(|a| {
                    if a.is_container_ref() {
                        a.deref_container()
                    } else {
                        a
                    }
                })
                .collect();
        (!items.iter().any(is_pair)).then_some(Self::Items(items))
    }
}

impl std::ops::Deref for SpreadArgs {
    type Target = [Value];

    fn deref(&self) -> &[Value] {
        match self {
            Self::Slip(items) => items,
            Self::Items(items) => items,
        }
    }
}
