# A routine's `state` writeback reads an env-free slot and skips the held cell

When a routine returns, each of its `state` variables is written back to the
state store. The two call paths that do it (`call_compiled_function_fast` and
the named-call path) carried identical loops. They looked the variable up in
the env by its name string first, which walks the whole scope chain to a miss
for an anonymous state variable, since that slot is no longer mirrored into
the env. Then they cloned the value and re-inserted it into the store,
although the store already held that very cell.

Both loops are now one helper, `sync_routine_state_locals`
(`src/vm/vm_call_state_seed.rs`), the exit-side mirror of
`load_routine_state_locals`. It reads an env-free slot directly, keeps the
env-first read for the others (a `.push` may have mutated the env's value in
place), and returns before cloning anything when the store already holds the
variable's binding.

On `roast/S04-declarations/state.t`'s hot line
(`sub foo () {$ = 42}; for ^N { $ = foo }`), callgrind, profiling build,
second run after the build, 200k iterations: 2,092.7M -> 2,014.3M Ir (-3.7%).
Refs #7573.
