# Two slang activations the parse could not make again

Retiring the separate slang activation interpreter (ADR-17558 §7.20) left two
`use`s that only it had activated. Both now died with "its `use` does not load
at parse time":

- overload::constant's suite passes a handler `sub` that a block declares:
  `{ sub integer { ... }; use overload::constant &integer; ... }` (#20289).
  The parse-time loader resolved only the unit's top-level routines. It now
  makes a block's `sub` for the `use` on its own, at parse time, and registers
  nothing: the block's own declaration installs it where the unit runs it.
- Test::Async's `Test::Async::Decl` activates a slang from its `sub EXPORT`
  (#20290). Like every `Test::` module, the BEGIN-time prologue left it to the
  mainline, so the parse never loaded it. A `Test::` module whose `use`
  activates a slang now loads when the parser reaches it.

The first one also uncovered a bug in parameterized roles. `R[%(i => &a)]`
and `R[%(i => &b)]` shared one `.WHICH` when the two routines had the same
name, because a non-value argument counted by its text. The slang host caches
its composition by the roles' `.WHICH`, so a second block's handler ran the
first block's. Such an argument now counts by its own identity.

Both distributions' suites match rakudo again.
