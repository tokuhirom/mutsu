# A steady-state `state` guard jumps past its init op

A `state` declaration compiles to `StateVarInitGuard` then `StateVarInit`.
Once the variable is initialized, the guard probed the state store, pushed a
`Nil` placeholder and jumped to `StateVarInit`. That op probed the store again,
only to find that the slot already held the stored cell.

For a lean anonymous `state $` (an env-free slot with no reader of its metadata
entry, `src/opcode/state_slot_flags.rs`) in that steady state, the guard now
does the one thing left, the slot's readonly unmark, and jumps past the init
op. One store probe now serves both ops
(`Interpreter::state_var_init_guard_step`). The JIT range scan adds a block
after the init op and emits a three-way branch there. `StateVarInit` also gets
a dedicated JIT shim (`vm_jit_state_init_step.rs`), so it no longer goes
through the generic `step` dispatch.

Callgrind, profiling build, second run after the build, 200k iterations of
`sub foo () {$ = 42}; for ^N { $ = foo }` (the hot line of
`roast/S04-declarations/state.t`):

- 1,588.0M Ir before the JIT shim;
- 1,543.1M Ir with the shim;
- 1,450.7M Ir with the guard fusion as well.

Together that is -8.6%, and -28.0% against the 2,014.3M before #20760.
Refs #7573.
