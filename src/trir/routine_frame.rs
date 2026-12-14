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
use crate::opcode::{CompiledFns, CompiledFunction};
use crate::runtime::Interpreter;
use crate::value::RuntimeError;

impl TrChunk {
    /// Record the file `cf`'s body was declared in, once it is known. A
    /// nested routine is compiled before its enclosing file is stamped
    /// (`CompiledFunction::stamp_source_file`), so this is set from wherever
    /// the stamped function is in hand; an unset file reads as the caller's.
    pub(crate) fn note_def_file(&self, cf: &CompiledFunction) {
        if let Some(file) = cf.source_file_sym() {
            let _ = self.def_file.set(file);
        }
    }
}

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
            let unit = self.unit_of_source_sym(Some(file));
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
        // A `fail` raised inside the body (a call that fails: `...`, a
        // missing `$*x`) ends the routine with a Failure value, exactly as
        // the untyped entries do at their routine boundary (#11728).
        match outcome {
            Err(e) if e.is_fail() => {
                let callable_id = self.registration_clone_id(
                    &self.current_package_sym().resolve(),
                    &chunk.name.resolve(),
                );
                if e.fail_passes_frame(callable_id) {
                    Err(e)
                } else {
                    Ok(TrOutcome::Value(self.fail_error_to_failure_value(&e)))
                }
            }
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
                    );
                    let (spec, memo, definite) = &resolved;
                    let fetched = self.fetch_checked_proxy_return(v, false)?;
                    let checked =
                        self.finalize_return_resolved(Ok(fetched), spec, *memo, *definite)?;
                    Ok(TrOutcome::Value(checked))
                }
                Some(check) => {
                    self.light_check_return_type(&check.spec, check.fast, check.smiley, &v)?;
                    Ok(TrOutcome::Value(v))
                }
                None => Ok(TrOutcome::Value(v)),
            },
            other => other,
        }
    }
}
