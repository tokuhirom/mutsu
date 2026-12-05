# A BEGIN after `use nqp` runs at parse time

The compiler compiles `use nqp` to nothing, and the same goes for `use soft`,
`customtrait`, `oo` and `class`. Even so, each counted as a prologue effect,
so every later top-level `BEGIN` waited for the BEGIN-time prologue (#20166).
These pragmas now count as inert, like `use strict`.

`MUTSU_TRACE=begin` now also names the statement that first holds the unit's
later `BEGIN`s in the prologue ("prologue effect: ..."). That is how `use
nqp` turned up in six test files. With this change, 74 BEGINs in 44 files
wait for the prologue, down from 78 in 47.
