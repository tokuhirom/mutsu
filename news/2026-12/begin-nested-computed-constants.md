# Nested computed constants are computed at parse time

A computed term constant in a routine, a block, a loop body or a package body
is now computed when the parser reaches it, as one at the program's top level
already was (ADR-20414, #20166). `for ^3 { constant G = ++$count }` computes
`G` once, and the unit variable it changes holds the change only at BEGIN time:
the scope's own run-time initializer runs after it, as on rakudo.

The BEGIN-time lifter now lifts the parse-time replay of such a constant like a
value-form `BEGIN`, so its bindings of the scope's variables run before the
scope's run-time statements. A role body's constant whose value the parse
computed no longer counts as an observable role-body statement, so it does not
hold later `BEGIN`s back in the prologue.
