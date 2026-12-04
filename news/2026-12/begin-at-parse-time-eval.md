# A parse-time BEGIN can EVAL while the unit has declared nothing

A top-level `BEGIN` of the program that called `EVAL`, read `$!` or `$/`, or
reached a name symbolically waited for the BEGIN-time prologue (#20166). Such
code can name anything at run time, which the static check cannot follow.

While the unit's finished statements have declared nothing yet (no variable,
routine, type or other named symbol), there is nothing of the unit for such
code to find. It can only reach imports and core names, at parse time as in
the prologue. So such a `BEGIN` now runs at parse time, as on rakudo:

- `BEGIN { plan 3; unless try EVAL(...) { skip-rest; exit } }`, at the top of
  a test file;
- `BEGIN { try { EVAL q[die "x"] }; say $!.^name }`.

A parse-time `BEGIN` also keeps its own `$!` and `$/`: what its `try` or
match sets no longer reaches the unit's.
