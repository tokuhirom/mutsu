# An `is rw` parameter refuses a read-only `for` topic read from a nested block

`r($_)` for `sub r($s is rw)` inside `for (1, 2) { try r($_) }` silently
boxed the bare topic value instead of dying with `X::Parameter::RW`. The `try`
block reads the loop's `$_` through the env rather than the loop's topic slot,
so its `WrapVarRef` wrapped the value as a variable reference. It now hands
the read-only topic over bare, as the slot-closed topic already did, and the
general binder, told whether the caller's `$_` was read-only when the call was
made (before the callee frame clears that mark), refuses the bare topic value
for an `is rw` parameter (#20827).
