# A routine's `state` slots skip the by-name frame seed

Entering a compiled routine seeds every local slot from the env by name, and
then a routine with `state` variables overwrites those slots from the
persisted state store. For a `state` slot the seed was dead work on every call
after the variable was initialized, and the expensive kind: a `state`
variable's name is bound in no caller, so the lookup walked the whole env
chain to miss.

The zero-parameter fast path and the named call path now skip the seed for a
`state` slot and fall back to it only when the store has no value for the slot
yet (its first call), so the frame holds exactly what it did before.

On `roast/S04-declarations/state.t`'s hot line
(`sub foo () {$ = 42}; for ^N { $ = foo }`), callgrind slope over 20k -> 100k
iterations: **14,370 -> 14,045 Ir per iteration (-2.3%)**; `walk_with_fallback`
falls from 1,330 to 1,004 Ir per iteration. Refs #7573.
