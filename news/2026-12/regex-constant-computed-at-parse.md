# A regex constant is computed when the parser reaches it

A `constant` whose initializer writes a regex (`constant R = /x/`) waited for
the unit's BEGIN-time prologue. It was then a prologue effect, so every later
`BEGIN` waited too, which rakudo does not do. Since #20558 the RakuAST frontend
carries a regex a parse-time run leaves, so the guard that held these constants
back (`constant_subset.rs::writes_regex`) is gone: such a constant is computed
at parse time like any other, and a later `BEGIN` runs at parse time and sees
it.

`t/control/begin-time-region-unwind.t` used a regex constant only to keep its
dying `BEGIN` in the prologue. It now uses a `need`, which the parse never
loads, and still checks the same unwind. The maintainer approved that test
change on #21073.
