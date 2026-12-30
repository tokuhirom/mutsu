//! A TRIR routine's entry on `routine_stack`.
//!
//! A TRIR frame used to be invisible to everything that reads
//! `routine_stack`, which counts routine frames: `CALLER::` (and its repeated
//! forms, validated against the stack's depth), backtraces, and every name
//! resolution that asks which compunit the running frame belongs to. An
//! untyped callee of a TRIR routine therefore saw one frame fewer than there
//! were, so `CALLER::CALLER::.BIND-KEY` from two calls down answered "frame is
//! gone". Each TRIR routine body now pushes the frame the untyped light path
//! pushes for the same call (`vm_call_light.rs`) and pops it on every exit.

use super::TrChunk;
use super::exec::TrOutcome;
use super::frame::TrFrame;
use crate::opcode::CompiledFns;
use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value};
use crate::vm::ReturningRoutine;

impl Interpreter {
    /// Run `chunk` as a routine body: under its own `routine_stack` frame,
    /// exactly as the light path runs an untyped body. The frame's package is
    /// the current one, which every door has already switched to the callee's
    /// (`trir_body_package`).
    ///
    /// The body also runs in its own compilation unit, as
    /// `enter_compilation_unit` does for the untyped entries: a call it makes
    /// resolves compunit-scoped names (#11081) and user operators for the
    /// callee's unit, not the caller's. An unset file keeps the caller's
    /// unit, as for the frame.
    pub(crate) fn run_trir_routine(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<TrOutcome, RuntimeError> {
        // An eager push lands above any deferred entries: push those first.
        self.trir_observe();
        let def_file = chunk.def_file.get().copied();
        self.push_routine_with_visibility(
            self.current_package_sym(),
            chunk.name,
            self.current_source_line(),
            self.executing_source_file_sym(),
            def_file,
            chunk.is_hidden_from_backtrace,
            0,
            false,
        );
        let saved_unit = def_file.map(|file| {
            let unit = self.io.unit_of_source_sym(Some(file));
            std::mem::replace(&mut self.current_unit, unit)
        });
        // The body's call sites adopt their own lines (`TrInnerCall::line`);
        // the caller's line is its own again once the body is done.
        let saved_line = self.cur_source_line;
        let outcome = self.run_trir_chunk(chunk, frame, compiled_fns);
        self.cur_source_line = saved_line;
        if let Some(saved_unit) = saved_unit {
            self.current_unit = saved_unit;
        }
        self.pop_routine();
        self.finish_trir_routine(chunk, outcome)
    }

    /// Run `chunk` as the body of a call made from another TRIR body
    /// (`CallTr`, or a `CallGen` served through its link): as
    /// [`Self::run_trir_routine`], except that its routine-stack entry is
    /// pushed only once an op that can observe it runs (ADR-8673 D1).
    // Cost: the body's, plus O(1) for the deferred entry.
    pub(crate) fn run_trir_inner_routine(
        &mut self,
        chunk: &TrChunk,
        frame: TrFrame,
        compiled_fns: &CompiledFns,
    ) -> Result<TrOutcome, RuntimeError> {
        if !super::lazy_frames::lazy_frames_enabled() {
            return self.run_trir_routine(chunk, frame, compiled_fns);
        }
        self.trir_defer_routine(chunk);
        let saved_line = self.cur_source_line;
        let outcome = self.run_trir_chunk(chunk, frame, compiled_fns);
        self.cur_source_line = saved_line;
        self.trir_finish_deferred_routine();
        self.finish_trir_routine(chunk, outcome)
    }

    /// The routine-boundary handling of a TRIR body's outcome, once its
    /// routine-stack entry is gone.
    // Cost: O(1) plus the return-type check.
    fn finish_trir_routine(
        &mut self,
        chunk: &TrChunk,
        outcome: Result<TrOutcome, RuntimeError>,
    ) -> Result<TrOutcome, RuntimeError> {
        let finished = self.check_trir_outcome(chunk, outcome);
        let package = self.current_package_sym();
        self.with_returning_frame(finished, || ReturningRoutine {
            package,
            name: chunk.name,
            def_file: chunk.def_file.get().copied(),
            is_hidden_from_backtrace: chunk.is_hidden_from_backtrace,
            line: chunk
                .return_check
                .as_ref()
                .map(|check| i64::from(check.line))
                .filter(|&line| line != 0),
        })
    }

    /// The value of a TRIR body's outcome, checked against its return type.
    // Cost: O(1) plus the return-type check.
    fn check_trir_outcome(
        &mut self,
        chunk: &TrChunk,
        outcome: Result<TrOutcome, RuntimeError>,
    ) -> Result<TrOutcome, RuntimeError> {
        // A signal that ends this routine is its value, and meets the return
        // type check below like any other.
        let outcome = match outcome {
            Err(e) if e.is_fail() => {
                return self
                    .trir_boundary_value(chunk.name, e)
                    .map(TrOutcome::Value);
            }
            Err(e) => self
                .trir_boundary_value(chunk.name, e)
                .map(TrOutcome::Value),
            ok => ok,
        };
        match outcome {
            // A declared return type checks the routine's value, as the
            // light call path's `light_finish_return` does: Nil, a Failure
            // and a type object of the type pass, a mismatch is
            // `X::TypeCheck::Return`.
            Ok(TrOutcome::Value(v)) => match &chunk.return_check {
                // A type the tag check cannot classify, whose resolution
                // needs no env (`Compiler::return_spec_env_free`): resolved
                // through the chunk's cache and finished as the full call
                // path finishes a natural completion (ADR-21102 §2.5).
                Some(check) if let Some(pkg) = check.cached_package => {
                    let resolved = self.resolve_return_spec_through(
                        &chunk.return_cache,
                        (pkg.as_str(), pkg),
                        &check.spec,
                        check.written.as_deref(),
                    );
                    let (spec, memo, definite) = &resolved;
                    let fetched = self.fetch_checked_proxy_return(v, false)?;
                    let checked =
                        self.finalize_return_resolved(Ok(fetched), spec, *memo, *definite)?;
                    Ok(TrOutcome::Value(checked))
                }
                Some(check) => {
                    self.light_check_return_type(&check.spec, check.fast, check.smiley, &v)?;
                    let v = match self.native_return(&check.spec, &v) {
                        Some(unboxed) => unboxed?,
                        None => v,
                    };
                    Ok(TrOutcome::Value(v))
                }
                None => Ok(TrOutcome::Value(v)),
            },
            other => other,
        }
    }

    /// The value of the TRIR routine `name` when `e` is a signal its boundary
    /// takes, or `e` again when the signal goes on unwinding. The routine's
    /// own routine-stack entry must be gone and its package still current.
    ///
    /// - A `fail` raised inside the body (a call that fails: `...`, a missing
    ///   `$*x`) ends the routine with a Failure value, exactly as the untyped
    ///   entries do at their routine boundary (#11728).
    /// - A `return` signal ends it with the value carried. `return` itself is
    ///   an op, but a call can raise one: `nextsame` and `nextwith` leave the
    ///   routine that calls them, not the candidate whose dispatcher they
    ///   advance (#23050). One aimed at another routine passes, by the same
    ///   test as in the untyped light call (`vm_call_light.rs`).
    // Cost: O(1), plus one registration lookup for a `fail` or a targeted
    // `return`.
    pub(super) fn trir_boundary_value(
        &mut self,
        name: crate::symbol::Symbol,
        e: RuntimeError,
    ) -> Result<Value, RuntimeError> {
        let is_return = e.is_return() && e.return_value.is_some();
        if !is_return && !e.is_fail() {
            return Err(e);
        }
        if is_return && e.return_target().is_none() {
            // The popped entry's index is the depth left on the stack.
            if e.catch_return_passes_frame(self.routine_stack().len()) == Some(true) {
                return Err(e);
            }
            return Ok(e.return_value.unwrap_or(Value::NIL));
        }
        // A body with blocks never runs here, so a target with a recorded
        // activation is another one of this routine: `0` names no such target.
        let callable_id =
            self.registration_clone_id(&self.current_package_sym().resolve(), name.as_str());
        if !is_return {
            return if e.fail_passes_frame(callable_id, 0) {
                Err(e)
            } else {
                Ok(self.fail_error_to_failure_value(&e))
            };
        }
        let passes = e
            .catch_return_passes_frame(self.routine_stack().len())
            .unwrap_or_else(|| {
                e.return_target()
                    .is_some_and(|target| !target.names(callable_id, 0))
            });
        if passes {
            Err(e)
        } else {
            Ok(e.return_value.unwrap_or(Value::NIL))
        }
    }
}
