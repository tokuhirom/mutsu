//! The dispatch protocol steps (ADR-21132 D2): what every method call does
//! before a method is chosen, as one ordered function.
//!
//! Junction autothreading, `Failure` handling and `Nil` absorption are not
//! methods of any owner, so they are not rows of the method table. Rakudo runs
//! them in its dispatcher (`raku-meth-call`'s junction and Failure handling)
//! before it looks the method up; mutsu does the same here. Each method entry
//! -- the `CallMethod` and `CallMethodMut` opcodes and
//! `call_method_with_values` -- calls [`Interpreter::dispatch_protocol_steps`]
//! once, and the hyper-method leaf asks [`Interpreter::nil_protocol_step`]
//! for its `Nil` items, so no entry keeps its own copy of a step.
//!
//! The steps are listed by name in [`ProtocolStep`] and nowhere
//! else: a by-name test in a call-method op that is not one of them is a
//! cascade arm, which ADR-11276 slice 5 deletes (ADR-21132 D6).

use super::*;
use crate::symbol::Symbol;
use crate::vm::vm_protocol_verdicts::{
    NilPredispatchVerdict, nil_dispatch_absorbs, nil_predispatch_verdict,
};

/// The protocol steps, in the order [`Interpreter::dispatch_protocol_steps`]
/// runs them. Their names are the `vm_stats` intercept labels.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ProtocolStep {
    /// The `X::Multi::NoMatch` of `.say(arg)` and kin on an unhandled
    /// Failure.
    FailurePrintNoMatch,
    /// `Failure`'s own methods, and the throw of an unhandled one.
    FailureOwn,
    /// `Junction`'s own methods.
    JunctionRow,
    /// Autothreading over a junction invocant.
    JunctionInvocant,
    /// Autothreading over a junction argument.
    JunctionArgs,
    /// `Nil`'s own methods (opcode entries and the hyper leaf only, as are
    /// the three below).
    NilOwnRow,
    /// A call to one of `Nil`'s methods that none of its candidates binds.
    NilRefused,
    /// The coercions `Nil` inherits from `Cool`.
    NilPredispatch,
    /// `Nil.FALLBACK`: every other name `Nil` does not answer itself.
    NilAbsorb,
}

impl ProtocolStep {
    /// Every step, in protocol order.
    #[cfg(test)]
    const ALL: [ProtocolStep; 9] = [
        ProtocolStep::FailurePrintNoMatch,
        ProtocolStep::FailureOwn,
        ProtocolStep::JunctionRow,
        ProtocolStep::JunctionInvocant,
        ProtocolStep::JunctionArgs,
        ProtocolStep::NilOwnRow,
        ProtocolStep::NilRefused,
        ProtocolStep::NilPredispatch,
        ProtocolStep::NilAbsorb,
    ];

    /// The step's name, its `vm_stats` intercept label.
    // Cost: O(1).
    pub(crate) const fn name(self) -> &'static str {
        match self {
            ProtocolStep::FailurePrintNoMatch => "failure-print-nomatch",
            ProtocolStep::FailureOwn => "failure-own",
            ProtocolStep::JunctionRow => "junction-row",
            ProtocolStep::JunctionInvocant => "junction-invocant",
            ProtocolStep::JunctionArgs => "junction-args",
            ProtocolStep::NilOwnRow => "nil-own-row",
            ProtocolStep::NilRefused => "nil-refused",
            ProtocolStep::NilPredispatch => "nil-predispatch",
            ProtocolStep::NilAbsorb => "nil-absorb",
        }
    }
}

/// Which method entry runs the protocol. The entry decides how an
/// eigenstate of a junction invocant is dispatched and which `Nil` steps run.
#[derive(Clone, Copy)]
pub(crate) enum ProtocolEntry<'c> {
    /// The `CallMethod` opcode: every step, the `Nil` absorb included unless
    /// a declaration of the program shadows the built-in answer.
    CallMethod(&'c CompiledCode),
    /// The `CallMethodMut` opcode: every step but the `Nil` absorb, which it
    /// applies after dispatch, when the method was not found
    /// (`exec_call_method_mut_op`).
    CallMethodMut(&'c CompiledCode),
    /// `call_method_with_values`, the entry of internal dispatch: no `Nil`
    /// step, since an internal call on `Nil` (a `max :by` comparator) must
    /// see `Nil` as a value, not as an absorbing receiver.
    Runtime,
}

impl ProtocolEntry<'_> {
    // Cost: O(1).
    fn stats_label(self) -> &'static str {
        match self {
            ProtocolEntry::CallMethod(_) => "callmethod",
            ProtocolEntry::CallMethodMut(_) => "callmethodmut",
            ProtocolEntry::Runtime => "runtime",
        }
    }
}

/// Which of the `Nil` steps a call runs.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum NilSteps {
    /// `Nil`'s own rows, its refused calls and the `Cool` coercion verdicts.
    Verdicts,
    /// The verdicts, then the absorb of every other name `Nil` does not
    /// answer through normal dispatch.
    VerdictsAndAbsorb,
}

/// One method call, as the protocol sees it.
pub(crate) struct ProtocolCall<'a> {
    pub target: &'a Value,
    pub method: &'a str,
    pub method_sym: Symbol,
    pub args: &'a [Value],
    pub modifier: Option<&'a str>,
}

impl Interpreter {
    /// Internal method calls do not necessarily pass through a method-call
    /// opcode. Run the same Failure protocol before choosing their method.
    // Cost: one receiver tag probe, plus the protocol step for a Failure.
    pub(super) fn dispatch_internal_failure_method(
        &mut self,
        target: &Value,
        method_sym: Symbol,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if !crate::builtins::method_table::failure::is_failure(target) {
            return Ok(None);
        }
        self.dispatch_protocol_steps(
            ProtocolEntry::Runtime,
            &ProtocolCall {
                target,
                method: method_sym.as_str(),
                method_sym,
                args,
                modifier: None,
            },
        )
    }

    /// Run the dispatch protocol steps ([`ProtocolStep`]) for one
    /// method call: `Some(answer)` when a step answered it, `None` when the
    /// call goes on to method lookup.
    // Cost: O(1) for a receiver and arguments no step applies to (tag probes
    // and one row lookup); a junction step costs O(e) dispatches, e = the
    // eigenstates threaded.
    pub(crate) fn dispatch_protocol_steps(
        &mut self,
        entry: ProtocolEntry<'_>,
        call: &ProtocolCall<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        let label = entry.stats_label();
        let ProtocolCall {
            target,
            method,
            method_sym,
            args,
            modifier,
        } = *call;
        // `Failure`. A modifier call (`$f.?nosuch`) explodes an unhandled
        // one too, as in Rakudo.
        if let Some(err) =
            crate::vm::vm_protocol_verdicts::failure_print_no_match(method, target, args)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                label,
                ProtocolStep::FailurePrintNoMatch.name(),
            );
            return Err(err);
        }
        if let Some(result) = self.failure_own_method(target, method, args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                label,
                ProtocolStep::FailureOwn.name(),
            );
            return result.map(Some);
        }
        // Junctions.
        if let Some(result) = self.junction_own_method(target, method, args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                label,
                ProtocolStep::JunctionRow.name(),
            );
            return result.map(Some);
        }
        if target.is_junction_value()
            && let ValueView::Junction { kind, values } = target.view()
            && Interpreter::junction_invocant_autothreads(method)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                label,
                ProtocolStep::JunctionInvocant.name(),
            );
            let mut results = Vec::with_capacity(values.len());
            for v in values.iter() {
                results.push(self.dispatch_eigenstate(entry, v, method, method_sym, args)?);
            }
            if let ProtocolEntry::CallMethod(code) | ProtocolEntry::CallMethodMut(code) = entry {
                // env<->locals coherence (Slice F): an invocant junction
                // threading a user method that mutates a captured outer or
                // `our` variable accumulates every eigenstate's write into
                // env, but only the last one's pending writeback would reach
                // the caller's slots. `dispatch_eigenstate` kept every
                // eigenstate's sources; write them all back here.
                self.apply_pending_caller_var_writeback(code);
            }
            return Ok(Some(Value::junction(kind, results)));
        }
        // `.map`'s `&code` does not bind a junction of Callables, and only a
        // junction receiver threads it (`Junction.map`, #20716): a built-in
        // `map` on any other receiver refuses it with `X::Cannot::Map`, as
        // rakudo does, instead of autothreading it (#21223). A user class's
        // own `map` keeps the ordinary dispatch, and the sub form
        // `map(any(...), ...)` still autothreads, as in rakudo.
        if method == "map"
            && !target.is_junction_value()
            && args.first().is_some_and(Value::is_junction_value)
        {
            let owner = self.dispatch_owner_name(target).to_string();
            if !self.has_user_method(&owner, "map") {
                self.validate_map_callable(args, target)?;
            }
        }
        if let Some(result) = self.maybe_autothread_method_args(target, method, args)? {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                label,
                ProtocolStep::JunctionArgs.name(),
            );
            return Ok(Some(result));
        }
        // `Nil`.
        let nil_steps = match entry {
            ProtocolEntry::CallMethod(_) => Some(NilSteps::VerdictsAndAbsorb),
            ProtocolEntry::CallMethodMut(_) => Some(NilSteps::Verdicts),
            ProtocolEntry::Runtime => None,
        };
        if let Some(steps) = nil_steps
            && target.is_nil()
            && !matches!(modifier, Some("+" | "*"))
        {
            // An absorb is only `Nil.FALLBACK`'s answer when no declaration
            // of the program (an `augment` of `Nil` or `Any`) answers it.
            let steps = if steps == NilSteps::VerdictsAndAbsorb
                && self.user_shadows_builtin(target, method_sym, args)?
            {
                NilSteps::Verdicts
            } else {
                steps
            };
            if let Some((step, result)) = self.nil_protocol_step(method, args, steps) {
                crate::vm::vm_stats::record_dispatch_entry_intercept(label, step.name());
                return result.map(Some);
            }
        }
        Ok(None)
    }

    /// Dispatch `method` on one eigenstate of a junction invocant. An opcode
    /// entry threads a junction argument, then tries the native method, then
    /// the compiled one, and keeps every eigenstate's by-name caller write
    /// (`pending_caller_var_writeback` retains on a miss) so the junction's
    /// writeback reaches every variable an eigenstate wrote, not only the
    /// last one's. The internal entry calls itself on the eigenstate.
    // Cost: one dispatch of `method`, plus O(w), w = the writebacks recorded.
    fn dispatch_eigenstate(
        &mut self,
        entry: ProtocolEntry<'_>,
        eigenstate: &Value,
        method: &str,
        method_sym: Symbol,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // An eigenstate that is a junction itself (`1 | (2 & 3)`) threads the
        // call further.
        if eigenstate.is_junction_value()
            && let ValueView::Junction { kind, values } = eigenstate.view()
        {
            let mut results = Vec::with_capacity(values.len());
            for v in values.iter() {
                results.push(self.dispatch_eigenstate(entry, v, method, method_sym, args)?);
            }
            return Ok(Value::junction(kind, results));
        }
        if let ProtocolEntry::Runtime = entry {
            return self.call_method_on_eigenstate(eigenstate, method, args);
        }
        // An eigenstate that is a not-yet-run Seq (`any(1, 2).grep(&f)`) runs
        // here, as the receiver of an ordinary call does before its row.
        let mut args = args.to_vec();
        let eigenstate = self.consume_seq_for_call(eigenstate.clone(), method, &mut args, false)?;
        let result = if let Some(threaded) =
            self.maybe_autothread_method_args(&eigenstate, method, &args)?
        {
            threaded
        } else if let Some(native) = self.try_native_method(&eigenstate, method_sym, &args) {
            native?
        } else {
            self.try_compiled_method_or_interpret_sym(eigenstate, method_sym, args)?
        };
        let pending: Vec<String> = self
            .coherence
            .pending_rw_writeback_sources
            .drain(..)
            .chain(
                self.coherence
                    .pending_caller_var_writeback
                    .drain()
                    .map(|sym| sym.resolve()),
            )
            .collect();
        for name in pending {
            self.record_caller_var_writeback(&name);
        }
        Ok(result)
    }

    /// The `Nil` steps of the protocol for a call of `method` on `Nil`:
    /// `Some((step, answer))` when one answers it; `None` for a name `Nil` answers through
    /// normal dispatch (`push`'s autovivification, `grep`, `say`, ...).
    // Cost: O(r + a), r = `Nil`'s rows of `method`, a = arguments, plus the
    // answering row's own cost.
    pub(crate) fn nil_protocol_step(
        &mut self,
        method: &str,
        args: &[Value],
        steps: NilSteps,
    ) -> Option<(ProtocolStep, Result<Value, RuntimeError>)> {
        // `Nil`'s own methods are its rows (`nil_own.rs`).
        if let Some(result) = self.nil_own_row(method, args) {
            return Some((ProtocolStep::NilOwnRow, result));
        }
        if let Some(err) = crate::vm::vm_protocol_verdicts::nil_refused_call(method, args) {
            return Some((ProtocolStep::NilRefused, Err(err)));
        }
        match nil_predispatch_verdict(method, args) {
            Some(NilPredispatchVerdict::Error(err)) => {
                return Some((ProtocolStep::NilPredispatch, Err(err)));
            }
            Some(NilPredispatchVerdict::Warn { message, resume }) => {
                return Some((
                    ProtocolStep::NilPredispatch,
                    self.raise_resumable_warning(&message, resume),
                ));
            }
            None => {}
        }
        if steps == NilSteps::VerdictsAndAbsorb && nil_dispatch_absorbs(method, args) {
            return Some((ProtocolStep::NilAbsorb, Ok(Value::NIL)));
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use super::ProtocolStep;

    /// The step list names each step once.
    #[test]
    fn protocol_step_names_are_unique() {
        let mut names: Vec<&str> = ProtocolStep::ALL.iter().map(|s| s.name()).collect();
        names.sort_unstable();
        names.dedup();
        assert_eq!(names.len(), ProtocolStep::ALL.len());
    }
}
