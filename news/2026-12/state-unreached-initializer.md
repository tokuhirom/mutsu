# A `state` initializer skipped by an early return runs on the next call

A routine that left before reaching its `state` declaration
(`return if $x; state $y = 5;`) used to persist the slot's default at frame
exit, so the next call found the variable "initialized" and skipped the
initializer: `f(1); f(0)` returned `Nil` instead of `5`. Frame-exit writeback
now persists a `state` local only once its `StateVarInit` has created the
store entry. Exposed by the roast refresh that dropped the rakudo TODO on
`S04-declarations/state.t`.
