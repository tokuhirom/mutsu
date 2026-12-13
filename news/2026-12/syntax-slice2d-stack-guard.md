# The native stack guard and the temp-name counter join the parser's side of the boundary

Part of ADR-21905 (the parser in its own crate). `runtime::stack_budget` (the address-space
budget for thread stacks) moved to a top-level `stack_budget` module next to `native_stack`, which
was its only reason to name the runtime; both, and `compile_session` (the counter that mints
parse-time temp names), are now on the list of modules that move to the syntax crate, which is
to provide the stack guard to embedders (ADR-21905 D9). `chain_compare` names
`crate::compile_session::mint` directly instead of through `compiler`. The runtime re-exports
`stack_budget`. The syntax-boundary baseline falls from 842 to 833.
