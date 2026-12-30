//! The ctor lane at the front of the `CallMethodMut` site (#19293).
//!
//! `Class.new(named...)` on a class the ctor lane holds is answered by
//! `try_ctor_early_lane`, which sits inside `exec_call_method_mut_named_op`.
//! Before it, the call walked the site's own layers -- the `.VAR` check, the
//! method-table and iterator lanes, the receiver-writeback bookkeeping of
//! `call_method_mut_site_around` (an env lookup of the receiver's name before
//! and after the call, the attribute-container prologue and epilogue) -- and
//! then the named op's receiver lanes (the push lane, the `.perl` rename, the
//! instance front, the parametric-role pun, the scalar, array-count and MOP
//! lanes). For a type-object receiver and the method `new` every one of them
//! declines: they act on a `.VAR`/`.perl` name, a built-in shaped receiver, an
//! instance's user method or accessor (there is no user `new` for an object the
//! lane takes, `ctor_lane_receiver_class`), a role pun, an `@!`/`%!` attribute receiver, or a receiver whose
//! name the method rebinds, and a constructor rebinds no name.
//!
//! The front calls the very same early lane from the site, keeping what
//! `call_method_mut_site_around` does for every call: the source line, the
//! `use fatal` explosion of a `Failure` argument, the resume point of an
//! error, the method-call scope `{*}` resolves against, and the drains of any
//! rw writeback or caller-local update the construction leaves behind. A miss
//! leaves the stack untouched and the site runs as before.

use super::*;

impl Interpreter {
    /// Answer the `CallMethodMut` at `code.ops[ip]` from the ctor lane when
    /// it is `Type.new(...)` on a type object the lane holds. `None`, with
    /// the stack untouched, on a miss.
    // Cost: O(a), a = arguments, as `try_ctor_early_lane`.
    pub(super) fn try_ctor_site_front(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> Option<Result<(), RuntimeError>> {
        let OpCode::CallMethodMut {
            name_idx,
            arity,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx,
            ..
        } = code.ops[ip]
        else {
            return None;
        };
        if self.caches.ctor_lane.is_empty() {
            return None;
        }
        let method_sym = code.const_sym(name_idx);
        if method_sym != crate::symbol::wk::new_method() {
            return None;
        }
        let target_idx = self.stack.len().checked_sub(arity as usize + 1)?;
        if !(self.stack[target_idx].is_package_value()
            || self.stack[target_idx].is_instance_value())
            || !self.coherence.pending_rw_writeback_sources.is_empty()
            || !self.coherence.pending_local_updates.is_empty()
        {
            return None;
        }
        self.sync_source_line(code, ip);
        let answer = self.in_method_call(|vm| {
            vm.try_ctor_early_lane(
                code,
                method_sym,
                arity as usize,
                None,
                false,
                arg_sources_idx,
            )
        })?;
        if let Err(e) = answer {
            self.record_call_resume_point(code, ip, &e);
            return Some(Err(e));
        }
        self.apply_pending_rw_writeback(code);
        self.drain_pending_local_updates_after_call(code);
        Some(Ok(()))
    }
}
