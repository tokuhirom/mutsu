# `++` through a user multi keeps every step of a named sub's variable

With a user `multi prefix:<++>` (or any `++`/`--` multi) in scope, the operator
compiles to a call, and the core candidate that wins for an `Int` operand has to
step the variable itself. A named sub that did `++$top` on a mainline variable
kept the first step and lost every later one (`11, 11, 11` where rakudo prints
`11, 12, 13`), and a sub nested in a routine lost its steps the same way (#20869).

The first call ran on the bytecode tier, which stepped the variable by name. The
later calls ran on the TRIR tier, whose generic call handed the operand over as
a plain value: it hands a container only to a parameter declared `is rw`, and
the user candidate (`Str $x`) is not. The core candidates are
`is rw`, so the TRIR rw mask now marks an increment routine's operand.

On the bytecode tier, a free variable read through its `GetLexFree` slot now
passes that slot's cell as the argument, and the core increment steps the cell
instead of looking the variable up by name. This follows ADR-19693 D1's
`Captured` source.
