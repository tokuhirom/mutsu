# The `eval` subsystem leaves `Interpreter`

ADR-10779 had deferred the `eval` subsystem because its classification rule mixed real state
(the `MAIN` flags, the REPL compiler object) with an implicit argument of the EVAL compile.
The rule is now split: `pending_eval_context_routine` is classified as a `handoff` side
channel, left as a direct field until D3 turns it into a parameter, and the other five fields
(`main_hidden_from_usage`, `explicit_run_main`, `nested_mode`, `repl_compiler`, `last_value`)
moved into `EvalState` (`src/runtime/eval_state.rs`). Its `fork_for_thread` states the thread
policy in one place: a spawned thread copies the `MAIN` flags and starts the REPL state fresh.
`Interpreter` drops from 73 to 69 direct fields; behaviour is unchanged.
