//! `$obj.zork(...)` on an instance of a user class that answers unknown names
//! with `method FALLBACK`.
//!
//! FALLBACK is asked last: the generic path first declines the call in every
//! built-in cascade (~85k instructions) and then calls `FALLBACK`, whose own
//! cost is ~10k. Whether a name gets there is a function of the class, the
//! name and the registry, so the place that makes the call
//! (`dispatch_instance_and_fallback`) records the pair
//! ([`Interpreter::note_fallback_reached`]) and the lane replays it. Reaching
//! that place is the proof that everything before it declined. What the pair
//! does not hold is kept out:
//!
//! * a class whose dispatch reads the instance (a `handles *` delegate, a
//!   built-in payload, `plain_method_lane_class_eligible`'s families);
//! * a name `.can` finds, which only this call's arguments failed to reach;
//! * an argument the generic path rewrites or threads over first
//!   ([`passes_as_it_is`]).
//!
//! The pairs are dropped with the other method caches when any method table
//! changes.

use super::*;

/// The most pairs recorded: a program that computes method names without end
/// keeps the generic path for the later ones.
const MAX_FALLBACK_SITES: usize = 4096;

/// Whether the generic path hands `arg` to the callee unchanged: no variable
/// wrapper, spread (`|@a`), Junction, `Proxy` or lazy sequence.
// Cost: O(1).
fn passes_as_it_is(arg: &Value) -> bool {
    !arg.is_varref()
        && !arg.is_proxy_value()
        && !matches!(
            arg.view(),
            ValueView::Junction { .. } | ValueView::Slip(_) | ValueView::LazyList(_)
        )
}

impl Interpreter {
    /// Record that a call of `method` on `target`, an instance of `class`,
    /// went to the class's `FALLBACK`.
    // Cost: O(m) once per (class, method), m = classes in the MRO.
    pub(crate) fn note_fallback_reached(&mut self, target: &Value, class: Symbol, method: &str) {
        if self.caches.fallback_sites.len() >= MAX_FALLBACK_SITES
            || !matches!(target.view(), ValueView::Instance { .. })
            || self.types.find_method_for(target)
            || crate::builtins::native_base::has_collection_payload(target)
            || crate::builtins::native_base::redirect(target, method).is_some()
            || !self.plain_method_lane_class_eligible(class)
            || !self.collect_can_methods_memo(target, method).is_empty()
        {
            return;
        }
        self.refresh_method_caches_for_generation();
        self.caches
            .fallback_sites
            .insert((class, Symbol::intern(method)));
    }

    /// Answer a call that is known to go to `FALLBACK`, popping the receiver
    /// and the arguments. `None` leaves the stack untouched and the call to
    /// the generic path.
    // Cost: O(1) while no call went to a FALLBACK; else O(a) for the guard,
    // a = arguments, plus the call of FALLBACK.
    pub(super) fn try_fallback_lane(
        &mut self,
        method: Symbol,
        arity: u32,
        modifier_idx: Option<u32>,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.caches.fallback_sites.is_empty()
            || modifier_idx.is_some()
            || self.accessor_ref().get()
        {
            return None;
        }
        let base = self.stack.len().checked_sub(arity as usize + 1)?;
        let class = self.stack.get(base)?.plain_instance_class()?;
        self.refresh_method_caches_for_generation();
        if !self.caches.fallback_sites.contains(&(class, method))
            || !self.stack.get(base + 1..)?.iter().all(passes_as_it_is)
        {
            return None;
        }
        let mut args = Vec::with_capacity(arity as usize + 1);
        args.push(Value::str(method.resolve()));
        args.extend_from_slice(self.stack.get(base + 1..)?);
        let target = self.stack.get(base)?.clone();
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        self.dispatch.method_dispatch_pure = false;
        // `None`: no candidate takes the call, which the generic path reports.
        let result = self.try_dispatch_compiled_method_direct_as_sym(
            class,
            &target,
            crate::sym!("FALLBACK"),
            &args,
        )?;
        self.stack.truncate(base);
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "fallback-lane");
        Some(result)
    }
}
