//! The method-table lane at the very front of the `CallMethodMut` and
//! `CallMethod` sites for an inert scalar receiver (`$s.chars`, `$i.abs`;
//! #19293), and for one an inline expression produced (`$d.bark().chars`).
//!
//! `vm_method_site_lane` answers such a call from its row, but only after the
//! site's own preamble: the out-of-band named-argument and lazy-named-argument
//! steps, the method-site
//! IC's arming, the ctor front, the `.VAR` check, and then the lane's guard
//! re-deciding what this front decides once. For a receiver that is a `Str`,
//! `Int`, `Num`, `Rat`, `FatRat`, `Complex` or `Bool` and a call with no
//! arguments (positional or out-of-band named), the preamble's steps all
//! decline: there are no arguments to take Pairs for or to be lazy, the IC
//! answers only an instance receiver, the ctor front only a type object, and
//! `.VAR` is a name the site's static verdict excludes.
//!
//! The plain `CallMethod` (`vm_call_method_site_lane`) reaches the same lane
//! after the IC's arming and its own admission checks. Its full path differs
//! by name (`.perl`, `.throw`, ...), which the static verdict already excludes
//! for an inline receiver, and by retyping a native array's answer, which a
//! scalar receiver never is. So the same front answers it, before the IC.
//!
//! The front answers only from the site's existing memo
//! (`CompiledCode::method_sites`, filled by the lane under the current
//! registry write generation) and only a `Handler::Pure` row, through
//! `method_table::invoke_on_inert_scalar`, the lane's own call for such a
//! receiver. It checks the lane's per-call guard (no accessor-ref marker, no
//! pending rw writeback or caller-local update, no user `^find_method`, no
//! wrap chain that may reach the receiver) and the site's static verdict. A
//! row answer that is a warning or an error is left to the lane, which
//! settles or reports it: the row is pure, so running it again there changes
//! nothing. Any miss leaves the stack untouched.

use super::vm_method_site_lane::{payload_matches, payload_row};
use super::*;
use crate::builtins::method_table::{self, Receiver};

impl Interpreter {
    /// The value the memoized pure row answers for the 0-arg `CallMethodMut`
    /// or `CallMethod` at `code.ops[ip]` on an inert scalar receiver, written in place of the
    /// receiver; `None` with the stack untouched otherwise.
    // Cost: O(1) plus the row's handler.
    pub(super) fn try_scalar_row_front(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        use crate::value::DispatchShape as S;
        let name_idx = match code.ops[ip] {
            OpCode::CallMethodMut {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
                named_spec_idx: None,
                ..
            }
            | OpCode::CallMethod {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            } => name_idx,
            _ => return None,
        };
        let receiver = self.stack.last()?;
        let shape = receiver.dispatch_shape()?;
        if !matches!(
            shape,
            S::Str | S::Int | S::Num | S::Rat | S::FatRat | S::Complex | S::Bool
        ) {
            return None;
        }
        if self.accessor_ref_pending
            || !self.pending_rw_writeback_sources.is_empty()
            || !self.pending_local_updates.is_empty()
            || crate::runtime::find_method_intercept::any_user_find_method()
            || !Self::method_site_static_ok(code, ip)
            || self.wrap_chains_may_reach(receiver)
        {
            return None;
        }
        let generation = self.registry_write_generation();
        let payload =
            code.method_sites
                .cached(code.constants.len(), name_idx as usize, generation)?;
        if !payload_matches(payload, Receiver::instance(shape), 0) {
            return None;
        }
        let row = payload_row(payload)?;
        let receiver = self.stack.last()?;
        let value = match method_table::invoke_on_inert_scalar(row, receiver, &[])? {
            Ok(value) => value,
            // A warning settles, and an error reports, on the lane's path.
            Err(_) => return None,
        };
        crate::vm::vm_stats::record_method_dispatch();
        self.set_pending_call_arg_sources(None);
        self.pending_call_arg_source_slots.clear();
        self.caches.ctor_lane_candidate = None;
        self.caches.method_site_ic_site = None;
        self.dispatch.method_dispatch_pure = true;
        if let Some(top) = self.stack.last_mut() {
            *top = value;
        }
        // As `finish_method_site_lane`: caller-var writebacks still pending
        // from earlier calls are claimed here, as the full path's post-call
        // drain claims them.
        self.apply_pending_caller_var_writeback(code);
        Some(Ok(()))
    }
}
