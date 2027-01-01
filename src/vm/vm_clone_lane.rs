//! `$obj.clone(:attr(v), ...)` on an instance of a user class: `Mu.clone`,
//! answered without the method cascade.
//!
//! On an instance of a user class that does not declare `clone`, the compiled
//! dispatch found no user method and handed the call to the interpreter's whole
//! instance cascade (`call_method_with_values` -> `dispatch_instance_and_fallback`,
//! ~65k instructions), whose `clone` arm is
//! [`Interpreter::native_instance_clone_value`]. EEL's fork copies its frames,
//! instructions and goals with `.clone(...)` (#17530). The lane calls that arm
//! directly, at the point the compiled dispatch has bound the arguments, for an
//! instance of a class [`Interpreter::plain_method_lane_class_eligible`]
//! admits (user-declared, not a CStruct, no `IO::Handle`/`IO::Path` base) whose
//! inherited `clone` is `Mu`'s (not a built-in parent's, as a `DateTime`
//! subclass's is), with no `clone` method or public `clone` attribute of its
//! own, called with named twiddles only. Every other
//! call falls through unchanged.

use super::*;

/// Whether the clone lane can store the twiddle value `held` as it is: no
/// argument wrapper and nothing still to be read.
// Cost: O(1).
fn settled_twiddle(held: &Value) -> bool {
    !held.is_varref()
        && held.with_deref(|value| {
            !value.holds_seq_body() && !matches!(value.view(), ValueView::LazyList(_))
        })
}

impl Interpreter {
    /// `Mu.clone` on a user-class instance; `None` leaves the call to the
    /// cascade.
    // Cost: O(1) for the guard (memoized class probes) plus the clone's own
    // O(a + t), a = attributes, t = twiddles.
    pub(super) fn try_clone_instance_lane(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method_sym != crate::sym!("clone")
            || self.types.method_wrapped_for(target, method_sym)
            || self.types.find_method_for(target)
            || !args.iter().all(|a| matches!(a.view(), ValueView::Pair(..)))
        {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !self.plain_method_lane_class_eligible(class_name)
            || !self.builtin_method_is_mus(class_name, method_sym)
            || self.has_user_method_sym(class_name.as_str(), method_sym)
            // `has $.clone` declares the class's own `clone` accessor.
            || self
                .resolve_user_method_or_accessor_sym(class_name.as_str(), method_sym)
                .is_some()
        {
            return None;
        }
        self.native_instance_clone_value(target, args)
    }

    /// `$obj.clone` / `$obj.clone(:attr(v))` before the method op's own probes,
    /// popping the receiver and the twiddles. `None` leaves the stack untouched
    /// and the call to the generic path, which asks the built-in rows of every
    /// ancestor first. `clone` binds no argument to a container, so the call's
    /// argument sources do not matter.
    // Cost: as `try_clone_instance_lane`; one name compare for another method.
    pub(super) fn try_clone_call_lane(
        &mut self,
        method_sym: crate::symbol::Symbol,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if method_sym != crate::sym!("clone")
            || modifier_idx.is_some()
            || quoted
            || self.accessor_ref().get()
        {
            return None;
        }
        let base = self.stack.len().checked_sub(arity as usize + 1)?;
        self.stack[base].plain_instance_class()?;
        // A twiddle whose value is still a variable's argument wrapper is
        // unwrapped by the generic path, which also reads a Seq or a lazy list
        // given to an `@` attribute.
        if !self.stack[base + 1..]
            .iter()
            .all(|arg| matches!(arg.view(), ValueView::Pair(_, held) if settled_twiddle(held)))
        {
            return None;
        }
        let target = self.stack[base].clone();
        let args = self.stack[base + 1..].to_vec();
        let result = self.try_clone_instance_lane(&target, method_sym, &args)?;
        self.stack.truncate(base);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        // Only a typed twiddle's `where` clause is user code.
        self.dispatch.method_dispatch_pure = args.is_empty();
        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "clone-lane");
        Some(result)
    }

    /// The same call from a compiled body (ADR-22989), its operands `args`
    /// read off the body's stack. The object's attributes are read as they
    /// are, so the caller has no store of its own held back.
    // Cost: as `try_clone_instance_lane`; one name compare for another method.
    pub(super) fn spec_clone_object(
        &mut self,
        method_sym: crate::symbol::Symbol,
        target: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method_sym != crate::sym!("clone") {
            return None;
        }
        target.plain_instance_class()?;
        args.iter()
            .all(|arg| matches!(arg.view(), ValueView::Pair(_, held) if settled_twiddle(held)))
            .then(|| self.try_clone_instance_lane(target, method_sym, args))?
    }
}
