# A BEGIN may assign a code variable at parse time

A plain code variable (`my &g`) is now a variable that a parse-time `BEGIN`
reaches, at the program's top level and in a block or routine (ADR-20414,
#20166). The parser models it as a `Callable`-typed container in its static
state, so `BEGIN say &g.^name` says `Callable` and `BEGIN &g = 5` fails its
type check, as on rakudo. `BEGIN &g = { 7 }` assigns the container that the
unit adopts. Two compiler fixes make this work. A store to `&g` that the
fragment reaches by name is no longer compiled as a store to a routine name.
A store to a routine name (`&foo = EXPR`, which is read-only) now evaluates
its right-hand side before it fails, as rakudo does. So a closure there is
compiled, and the closed analysis sees the variables that closure reaches.
