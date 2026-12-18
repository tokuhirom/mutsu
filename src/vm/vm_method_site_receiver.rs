//! The method-site lane's receiver classification (ADR-21132 D5): what the
//! receiver on the stack is to the method table, decided before the site's
//! inline cache is consulted.
//!
//! A `$`-held hash (`my $h = %h; $h.elems`) is an itemized `Hash`: the same
//! `HashData` with the itemization flag set (ADR-0040). Its `DispatchShape` is
//! deliberately none, because `.raku` reads the flag to print the `$` sigil,
//! so before this step every call on it ran the whole `CallMethodMut` path
//! (#22219). Every method but the container's own (`.raku`/`.perl`/`.item`/
//! `.self`/`.VAR`) reads through the item to the hash, which is what the full
//! path's receiver step does too (`receiver_step::step`, `Why::Decont`). The
//! lane classifies it the same way: the receiver is the plain `Hash` and the
//! row runs on it. The itemized `Array` needs no such step, because its kinds
//! already have the `Array`/`List` shape.

use super::*;
use crate::builtins::method_table::{Receiver, receiver_step};

/// The receiver the lane answers a call on.
pub(super) struct SiteReceiver {
    /// The receiver's table shape, or `None` for a shapeless receiver (a user
    /// class's instance or type object, `Any`, ...).
    pub(super) shape: Option<Receiver>,
    /// The decontainerized receiver the row runs on, when it is not the value
    /// on the stack.
    pub(super) decont: Option<Value>,
}

impl Interpreter {
    /// Classify the receiver at `self.stack[base]` for a call of constant
    /// `name_idx` with `arity` arguments, or `None` to run the full path.
    // Cost: O(1) tag probes; a lazy `Match` adds the cursor lane's memo probe,
    // an itemized hash a short method-name compare and a `Gc` clone.
    #[inline]
    pub(super) fn classify_site_receiver(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: usize,
        base: usize,
    ) -> Option<SiteReceiver> {
        let target = &self.stack[base];
        if let Some(shape) = Receiver::of(target) {
            return Some(SiteReceiver {
                shape: Some(shape),
                decont: None,
            });
        }
        // A grammar cursor answers as a `Match` when its grammar leaves the
        // method to `Match` (`vm_cursor_match_lane`).
        if arity == 0 && target.is_lazy_match_value() {
            let shape = self.cursor_match_lane_receiver(code.const_sym(name_idx), base)?;
            return Some(SiteReceiver {
                shape: Some(shape),
                decont: None,
            });
        }
        if target.hash_is_itemized() {
            let method = crate::vm::vm_value_helpers::const_str(code, name_idx);
            if method != "VAR" && !receiver_step::observes_container(method) {
                let plain = target.clone().with_hash_itemized(false);
                return Some(SiteReceiver {
                    shape: Receiver::of(&plain),
                    decont: Some(plain),
                });
            }
        }
        Some(SiteReceiver {
            shape: None,
            decont: None,
        })
    }
}
