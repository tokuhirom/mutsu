# A BEGIN may call a routine naming a type the parse made

A parse-time `BEGIN` that calls a unit routine whose signature or body names
a type or an enum value the parse made now runs at parse time (ADR-20414,
#20166). Such a type is a top-level subset, enum or class
(`subset Odd of Int where * % 2; sub f(Odd $x) { $x }; BEGIN f(3)`). The
routine's closed analysis (`closed_routine_names`) consults the same reach
of parse-made top-level types that the `BEGIN`'s own body does. A name that
a scope around a nested `BEGIN` binds is left out, since the run would bind
it to that scope's type. Before this change the routine was refused, so the
`BEGIN` and every later one of the unit stayed in the prologue.
