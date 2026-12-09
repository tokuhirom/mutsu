# A lean anonymous `state $` stops paying for its declaration

An anonymous state variable (a bare `$`, minted as `__ANON_STATE#<id>__`) that
is env-free and whose metadata entry has no reader
(`src/opcode/state_slot_flags.rs`) can be reached by nothing but its own slot.
Four per-execution costs on its path had no observer:

- **The declaration step.** `SetVarDynamic` cleared the name's dynamic flag,
  type constraint, atomic key and readonly mark, and recorded the name in the
  block and loop declaration sets. Every one of those is keyed by a name no
  source text spells and no closure has free. The interpreter now returns at
  once for such a declaration (`CompiledCode::set_var_dynamic_is_inert`), and
  the JIT emits nothing for it.
- **The bound-slice lane of a cell store.** `$ = 42` into the variable's cell
  asked the metadata lanes first, and the first lane dereferenced the cell to
  ask whether it held a bound slice. The cell lane now asks after it has seen
  the cell hold a plain scalar, which already answers that.
- **The call's env boundary.** `call_compiled_function_fast` opened a scoped
  env child for any body with locals. A body whose only locals are such slots
  writes nothing a caller could see through the env, so it now runs without
  one (`CompiledCode::has_env_reaching_locals`).
- **The steady-state `StateVarInit`.** When the slot already holds the cell
  the store holds (loaded at routine entry, or left by the previous loop
  iteration), the op returns instead of cloning the cell back into the slot.

Callgrind, profiling build, second run after the build, 200k iterations of
`sub foo () {$ = 42}; for ^N { $ = foo }` (the hot line of
`roast/S04-declarations/state.t`): 2,014.3M -> 1,588.0M Ir (-21.2%), against
the branch base. Refs #7573.
