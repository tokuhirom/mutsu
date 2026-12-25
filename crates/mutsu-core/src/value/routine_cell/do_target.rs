//! The code object a by-name call of a routine whose chain is a bound
//! `$!do` body alone dispatches through (`Inner::do_call_target`).

use super::RoutineCell;

impl RoutineCell {
    /// The code object kept for by-name calls of a routine whose chain is a
    /// bound `$!do` body alone (`Inner::do_call_target`), when one is.
    // Cost: O(1).
    pub fn do_call_target(&self) -> Option<crate::value::Value> {
        self.peek()
            .do_call_target
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone()
    }

    /// Keep `target` as the code object by-name calls dispatch through, if
    /// the chain is still exactly a bound `$!do` body (`is_do_only` judges
    /// it under the same lock a chain edit takes).
    // Cost: O(c), c = entries of the chain.
    pub fn keep_do_call_target(
        &self,
        target: &crate::value::Value,
        is_do_only: impl FnOnce(&[(u64, crate::value::Value)]) -> bool,
    ) {
        let chain = self
            .peek()
            .wrappers
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if is_do_only(&chain) {
            *self
                .inner()
                .do_call_target
                .write()
                .unwrap_or_else(std::sync::PoisonError::into_inner) = Some(target.clone());
        }
    }
}
