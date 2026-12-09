# An anonymous `state` and a rename leaf stop writing the call's env

Two per-call env writes on the interpreter's function-call path had no reader
in the common case.

`StateVarInit` mirrored every `state` variable into the env and published its
`__mutsu_state_key::<name>` metadata entry on each execution. In a routine's
fresh call scope that was two env probes that walked the scope chain to a
miss, plus an insert that allocated the scope's table, which the return then
dropped. For an anonymous state variable (a bare `$`, which the parser names
`__ANON_STATE#<id>__`) nothing can read either by name: no source text spells
the name, so no `EVAL`, symbolic lookup or pseudo-package reaches it. The
slot and the state store already share one cell. A new finalize step
(`src/opcode/state_slot_flags.rs`) marks such a slot env-free when the
chunk also has no compiler-emitted by-name reader for it, no reflective
access and no body that runs by name. Its metadata entry is skipped when no
nested compiled closure has it free; a thunk such as `($++ for ^3)` still
reads it. Named state variables keep both writes. Their env mirror carries
more than the static analyses see (a typed `state Int $t`'s store, a
same-named `state $n` in a sibling routine's branch), as does the collapsed
`__ANON_STATE#` name an explicit `state $` declarator shares.

The light named-call bind wrote every rename leaf (`:color(:$colour)`) into
the overlay env. Each leaf now carries its slot's `needs_env_sync` flag and
follows the same rule as a plain parameter.

Callgrind, profiling build, second run after the build, 200k iterations, against
the branch base:

- `sub foo () {$ = 42}; for ^N { $ = foo }` (`roast/S04-declarations/state.t`'s
  hot line): 2,713.0M -> 2,224.7M Ir (-18.0%).
- `sub foo(:color(:$colour)) { $colour + 1 }; for ^N { $s += foo(:color($_)) }`:
  1,205.8M -> 1,052.6M Ir (-12.7%).

Refs #7573.
