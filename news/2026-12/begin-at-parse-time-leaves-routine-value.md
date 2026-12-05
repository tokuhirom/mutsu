# A parse-time BEGIN may leave a routine in a variable

`BEGIN my $q = sub { ... }` runs while the unit is parsed. Its replay then
carries the routine it made as a literal. The RakuAST conversion of the unit
tried to read that routine back as one the parser had built. It could not,
so the whole program died with "does not round-trip through RakuAST: literal
Sub" (#20166). Formatting the error message could also run out of memory,
because a routine's `Debug` form includes its whole lexical environment.

The routines a parse-time `BEGIN` left are now recorded and carried as the
objects they are. The conversion's error for an unconvertible literal names
only its type.
