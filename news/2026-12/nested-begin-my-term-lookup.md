# A nested BEGIN that calls `MY::name()` runs at parse time

A `BEGIN` nested in a routine that called `MY::helper()` was refused by the
closed analysis as "a symbolic lookup", and kept in the BEGIN-time prologue
with every later nested `BEGIN` of the unit behind it (ADR-20786).

`MY::name` of a literal sigilless name is not an open-ended lookup: it reads
the term `name` of the lexical scopes, never the routine `&name`. On rakudo
`MY::helper()` therefore finds no routine even when the scope declares
`sub helper`. The analysis now reads such a lookup as the term it names. When
no scope open at the parse position binds that term (a sigilless variable,
constant, type or enum value), no variable of the scopes or the unit has the
name and it is no core name, the lookup finds nothing at parse time as in the
prologue, so the `BEGIN` runs at parse time. A bound term still keeps it.

`t/control/begin-prologue-inner-calls.t` now keeps 5 BEGINs, down from 7
(#20166). The bare spelling `MY::name` (no call) still looks up `&name` at run
time, which is #20831.
