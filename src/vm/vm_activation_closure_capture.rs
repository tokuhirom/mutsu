//! A closure created in a sub frame linked to its declaring activation
//! (`capture_lexsub_activation`, #12692) takes a free variable the
//! activation binds from that activation, never from the program scope
//! the frame is chained over (#22750).
//!
//! The capture walk merges the creating chain's tiers over its fallbacks,
//! and below such a frame's root lies the program scope: a block-declared
//! sub whose `$i` is the block's, called by name, closed its closures over
//! the program's `$i` instead, so `{ $i++ }` stepped the wrong variable.

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Bind the free variable `sym` in the closure capture `env` as the
    /// running frame resolves it, when the frame's declaring activation
    /// binds it ([`Env::frame_capture_holds`]). A no-op in any other frame.
    // Cost: O(1) outside an activation-linked frame; else O(d + l),
    // d = tiers above the frame root, l = the activation's layers.
    pub(super) fn capture_activation_binding(&self, sym: Symbol, env: &mut Env) {
        if !self.env().frame_capture_holds(sym) {
            return;
        }
        if let Some(val) = self.env().get_sym(sym) {
            env.insert_sym(sym, val.clone());
        }
    }
}
