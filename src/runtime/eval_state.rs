//! The `eval` subsystem of ADR-10779: the state behind the REPL and the
//! end-of-program `MAIN` dispatch -- the compiler object and persistent
//! contexts of `nqp::getcomp("Raku")`, the REPL's last expression value, and
//! the `MAIN`/`RUN-MAIN`/nested-`is_run` flags.
//!
//! It also holds [`EvalState::context_routine`], how `EVAL ..., context =>
//! $ctx` classifies its `return`: extent state of the running EVAL, which a
//! nested context-less EVAL inherits (ADR-21711 E4).

use super::*;

#[derive(Default)]
pub(crate) struct EvalState {
    /// Body fingerprints (see [`crate::ast::function_body_fingerprint`]) of MAIN
    /// candidates declared `is hidden-from-USAGE`. Such a candidate is skipped
    /// when generating the usage message (but still participates in dispatch).
    pub(crate) main_hidden_from_usage: Arc<std::collections::HashSet<u64>>,
    /// Set once the program explicitly calls `RUN-MAIN`. When set, the implicit
    /// end-of-program `MAIN` dispatch is suppressed: a program that drives MAIN
    /// itself via `RUN-MAIN` (as the `S06-other/main-refactored` spec does) must
    /// not have mutsu re-run MAIN a second time — Rakudo has no separate implicit
    /// dispatch, `RUN-MAIN` *is* the mechanism.
    pub(crate) explicit_run_main: bool,
    /// When true, `exit` sets the `halted` flag instead of calling
    /// `std::process::exit()`.  Used by in-process `is_run` so that
    /// the nested interpreter does not kill the parent process.
    pub(crate) nested_mode: bool,
    /// State behind `nqp::getcomp("Raku")`'s compiler object and the
    /// `nqp::ctx` family: the persistent eval contexts a REPL keeps between
    /// `.eval` calls (ADR-0122, `runtime::repl_compiler`). Boxed: it is
    /// idle in almost every program, and `Interpreter` lives on the stack.
    pub(crate) repl_compiler: Box<repl_compiler::ReplCompilerState>,
    /// Last expression value from VM execution, used by REPL for auto-display.
    pub(crate) last_value: Option<Value>,
    /// Which `EVAL` call of which running chunk (its address) ran last, as an
    /// index into `CompiledCode::eval_scopes`: `OpCode::EvalSite` sets it just
    /// before the call, for the checks that compile the snippet.
    pub(crate) site: Option<(usize, u32)>,
    /// ADR-0037 §2.3: how `EVAL ..., context => $ctx` should classify the
    /// snippet's `return`, computed once by `builtin_eval` from `$ctx`'s
    /// stamped routine identity (`Interpreter::eval_context_routine`) and
    /// consumed by `compile_block_value_opts`/`carrier_compile_ctx_key` while
    /// compiling the EVAL unit's mainline. `None` means either no `context`
    /// argument was passed at all, or it carried no routine identity — both
    /// leave the ambient `enclosing_routine_exists()`-driven classification
    /// unchanged. Saved/restored around the `EVAL` call, since a nested EVAL
    /// sets and restores its own. That save/restore is what lets a nested
    /// context-less EVAL inherit the outer classification (ADR-21711 E4).
    pub(crate) context_routine: Option<EvalContextRoutineState>,
}

impl EvalState {
    /// The state a spawned thread starts with: the program's `MAIN` flags
    /// (a thread may call `exit`, which must honour `nested_mode`), but no
    /// REPL contexts and no last value.
    // Cost: O(1) (one `Arc` clone).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self {
            main_hidden_from_usage: Arc::clone(&self.main_hidden_from_usage),
            explicit_run_main: self.explicit_run_main,
            nested_mode: self.nested_mode,
            ..Default::default()
        }
    }
}
