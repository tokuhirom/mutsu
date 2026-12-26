//! A threaded `@x.push(v)` whose receiver is an array held by value (#20195).

use super::*;

impl Interpreter {
    /// `push` on `target` in a threaded program, for a receiver the shared
    /// store's name lane does not take: an attribute, a parameter's container,
    /// any array that is not a plain lexical `@name`. An `Array` runs
    /// `Array.push`'s row directly (`method_table::mutating::array`), which
    /// appends through the array's shared node under the container-structure
    /// lock its one entry (`invoke_mut`) takes once mutator threads live
    /// (ADR-0068 §4), so a racing push from another thread is excluded as on
    /// the by-name path. `None` for a user override of `push` on `Array` and
    /// for any other receiver, which keep the by-name dispatcher.
    // Cost: O(k) amortized, k = elements pushed, plus the lock; O(1) to decline.
    pub(super) fn push_by_value_row(
        &mut self,
        target: &Value,
        val: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(target.view(), ValueView::Array(..))
            || self.native_lever_a_user_override_sym(target, crate::sym!("push"))
            || self.types.wrap_chains_may_reach(target)
        {
            return None;
        }
        let mut storage = target.clone();
        self.native_array_storage_mut(&mut storage, "push", std::slice::from_ref(val))
    }
}
