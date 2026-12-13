# Sub calls check a name's unit scoping with one look at each table

Before a sub call may use the name-keyed light-call caches, the interpreter
asks whether the name is scoped to one compilation unit: a main-program sub
that shadows a module's, a module-private sub, or a module's own `our sub`.
That question borrowed the shared module tables six times per call. It now
borrows each table once.

A JIT-off call asks it once or twice, and a reduced
`tak(18, 12, 6)` runs 0.56% fewer instructions, and `bench-tak` and `bench-fib` (JIT off) each 0.57% fewer (#20099).
