# A parse-time BEGIN may take a core operator as a value

A top-level `BEGIN` of the program that took a core operator as a value
(`&[==]`, `&infix:<cmp>`) waited for the BEGIN-time prologue, and so did every
compile-time effect after it (#20166). Version::Raku and VERS do this when they
add the core comparison operators as methods of their version class at BEGIN
time.

It now runs at parse time, as on rakudo. An operator name counts as a core
name: when the unit declares or imports an operator of that name ahead of the
`BEGIN`, the `BEGIN` still waits for the prologue, which sees the unit's own.
