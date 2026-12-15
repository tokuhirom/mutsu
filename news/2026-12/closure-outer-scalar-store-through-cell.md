# A closure's store to an outer scalar writes its captured cell directly

A closure that assigns a variable of the scope that made it
(`my $state = 0; my &w = -> $x { $state = $x }`) compiled the store to a by-name
`SetGlobal`, which resolved the name on every call and walked the whole by-name
store cascade before reaching the write through the shared cell the variable was
boxed into when the closure captured it. Terminal::ANSIParser's state machine
does this two or three times per parsed byte (#17429).

`compute_upvalues` now gives such a variable an upvalue index too and rewrites
the store to `SetUpvalue`, which writes through the cell the upvalue array froze,
and the closure's reads of the same variable read that cell. A store the lane
cannot prove equal to the by-name one (a bind, a typed or aliased name, an
aggregate or `Nil` payload, a non-cell capture) still runs the by-name store
(ADR-18244 stage B, #18274).
