//! `<seq>.join` / `.sum` / `.flat` / `.Array` / `.List` / `.eager` / `.any` (and the other junction makers)
//! with no arguments, and `<seq>.flat(:hammer)`, on a plain `Seq` (#22833).
//!
//! A small `.map` hands back a deferred `Seq`, and the consumer that follows
//! (`@a.map(*.WHICH).join`) walked the whole `CallMethod` probe chain before it
//! reached the `Seq`'s consumption and the native row: ~15 probes for
//! receivers this one cannot be (shaped arrays, lazy slips, `does Sequence`
//! classes, hash and baggy subclasses, proxies, frame rows, accessor reads),
//! about 3.5k instructions per call. This lane goes straight to the two steps
//! that matter for a plain built-in `Seq`: consume it the way the full path
//! does (`consume_seq_for_call`), then run the native row.
//! `%bounds.values.flat(:hammer).any ~~ Callable:D` of Math::NIntegrate is
//! two such calls in a row.
//!
//! It declines (leaving the stack untouched) when anything could make the full
//! path answer differently: a modifier, a quoted or spread call, a user
//! `^find_method`, any wrapped method, a user override of the row, a row a
//! user declaration skips, or a receiver that is not a plain `Seq` (an
//! instance of a subclass is an `Instance`, a lazy list a `LazyList`). After
//! consumption the row always runs on the consumed value; a row that declines
//! hands that value to the full path, which would have consumed the `Seq` to
//! the same value first.

use super::*;

impl Interpreter {
    /// Answer an argument-less call of [`consumes_plainly`]'s methods on a
    /// plain `Seq` at a `CallMethod` site, popping the receiver. `None`: the
    /// call keeps the probe chain and nothing was changed.
    // Cost: O(1) to decline; otherwise the Seq's consumption plus the row.
    pub(super) fn try_seq_consumer_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        if !consumes_plainly(name.raw) {
            return None;
        }
        self.seq_consumer_call(name, None)
    }

    /// `<seq>.flat(:hammer)`, as [`Self::try_seq_consumer_lane`]. The caller
    /// has refused a modifier, a quoted name and a spread argument.
    // Cost: O(1) to decline; otherwise O(t), t = leaves of the Seq.
    pub(super) fn try_seq_hammer_lane(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
    ) -> Option<Result<Value, RuntimeError>> {
        let hammer = self.stack.last()?;
        let ValueView::Pair(key, set) = hammer.view() else {
            return None;
        };
        if key.as_str() != "hammer" || !matches!(set.view(), ValueView::Bool(true)) {
            return None;
        }
        self.seq_consumer_call(name, Some(hammer.clone()))
    }

    /// The lane's call: `named` is the one named argument, still on the stack
    /// above the receiver.
    // Cost: as `try_seq_consumer_lane`.
    fn seq_consumer_call(
        &mut self,
        name: super::vm_call_method_ops::MethodName<'_>,
        named: Option<Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if self.types.registry().method_sym_ever_wrapped(name.sym)
            || self.types.pending_proxy_subclass_attr.is_some()
        {
            return None;
        }
        let args = named.as_slice();
        let receiver_at = self.stack.len().checked_sub(args.len() + 1)?;
        let target = &self.stack[receiver_at];
        let ValueView::Seq(body) = target.view() else {
            return None;
        };
        // `.flat` on a gather flattens it as it is pulled (ADR-11678), and on
        // a `.map` / `.grep` nothing has read yet as well (#24307).
        if name.raw == "flat"
            && (body.is_gather_source()
                || (body.has_map_grep_stream_source() && !self.map_grep_is_silent(&body)))
        {
            return None;
        }
        let target = target.clone();
        if self.native_lever_a_user_override_sym(&target, name.sym) {
            return None;
        }
        match self.call_skips_rows(&target, name.sym, args) {
            Ok(false) => {}
            Ok(true) | Err(_) => return None,
        }
        self.stack.truncate(receiver_at);
        self.dispatch.call_arg_source_slots.clear();
        self.dispatch.set_pending_call_arg_sources(None);
        // The full path takes an accessor-ref request (`$seq.Array.push(...)`
        // asks its receiver for a container) before it runs anything. A `Seq`
        // has no container to give.
        let want_ref = self.accessor_ref().take();
        let consumed = match self.consume_seq_for_call(target, name.raw, &mut [], false) {
            Ok(consumed) => consumed,
            Err(e) => return Some(Err(e)),
        };
        // The junction makers are `Any`'s rows, which the native entry leaves
        // to the by-name dispatcher for a `Seq` not consumed yet.
        let answer = if makes_junction(name.raw) {
            crate::builtins::method_table::invoke_owner(self, &["Any"], name.raw, args, || {
                consumed.clone()
            })
        } else if name.raw == "eager" {
            crate::builtins::method_table::invoke_owner(
                self,
                &["Seq", "Any"],
                name.raw,
                args,
                || consumed.clone(),
            )
        } else {
            self.try_native_method(&consumed, name.sym, args)
        };
        match answer {
            Some(result) => {
                self.dispatch.method_dispatch_pure = true;
                crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "seq-consumer");
                Some(result)
            }
            None => {
                // The full path runs on the consumed value, as it would have
                // after its own consumption step.
                self.accessor_ref().set(want_ref);
                self.stack.push(consumed);
                self.stack.extend(named);
                None
            }
        }
    }
}

/// The methods the lane answers without arguments: each reads the consumed
/// `Seq`'s elements through its native row alone.
// Cost: O(1), a short name compare.
fn consumes_plainly(method: &str) -> bool {
    matches!(method, "join" | "sum" | "flat" | "Array" | "List" | "eager") || makes_junction(method)
}

/// The methods that make a junction of the receiver's elements.
// Cost: O(1), a short name compare.
fn makes_junction(method: &str) -> bool {
    matches!(method, "any" | "all" | "one" | "none")
}
