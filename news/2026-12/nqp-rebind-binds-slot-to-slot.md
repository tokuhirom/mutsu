# `$t := $u` inside a loop binds slot to slot

Rebinding a scalar variable to another one inside a loop (`$t := $u`, or a
sunk `($t := $u)` in an `nqp::while` body) used to run the general bind store
on every iteration. That store resolves both names through the environment,
the unit-level lexicals and the alias tables. It cost about 15,000
instructions per rebind.

This is stage N2 of ADR-9291. Such a statement now compiles to one
`BindLocalScalar` op. When neither variable is read by name (no `EVAL`, no
`state` or `our`) and the source holds a writable container, the op binds
directly: it puts that container in the target's slot or, when a closure
captured the target, inside the binding cell the closure shares. Anything else runs the general
store as before. The JIT also takes the op now, so a loop holding a rebind no
longer leaves the compiled body on every iteration.

A loop with a rebind now costs about 1,300 instructions per iteration
instead of about 15,000. The rebind itself is about 300 of them. `MUTSU_BIND_LOCAL_SLOT=off` turns the
fused op off. A bind to a value or to an array (`$t := 5`, `$t := @a`) still
runs the general store.
