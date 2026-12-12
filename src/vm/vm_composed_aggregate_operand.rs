//! A composed aggregate seen at a VM op's entry (ADR-20967 §3.2, #21224).
//!
//! `does` on an Array or Hash composes onto the shared node and leaves every
//! binding holding the plain aggregate. An op whose behaviour a role can
//! override (a subscript through `AT-KEY`, an assignment through `STORE`)
//! views such an operand as `Mixin(aggregate, composition)` once, at the
//! op's entry, and the Mixin paths behind it serve the override. The view is
//! taken here and not inside the paths themselves: they re-enter with the
//! Mixin's inner value, which must stay plain there or the view recurses.

use super::*;

impl Interpreter {
    /// Replace the stack operand `depth` places below the top (0 = the top)
    /// with its composed aggregate's current view, when it holds one.
    // Cost: O(1) for an operand whose node carries no composition (one tag
    // check and a null check); O(l) otherwise, l = layers.
    #[inline]
    pub(super) fn view_composed_aggregate_operand(&mut self, depth: usize) {
        let Some(at) = self.stack.len().checked_sub(depth + 1) else {
            return;
        };
        if let Some(view) = Self::aggregate_current_view(&self.stack[at]) {
            self.stack[at] = view;
        }
    }
}
