# `with`/`without` blocks that never touch `$_` no longer tag their source

`with $x { ... }` and `without $x { ... }` bind `$_` to `$x`'s container so
that the block can write `$x` through it. When the block never names `$_`
(it only calls routines, assigns other variables, or leaves with `next`,
`last` or `return`), that alias cannot be observed, and the compiler now
skips it. The variable then keeps its fast slot-only declaration instead of
an env mirror. Before, only the statement-modifier form with a plain-value
body was recognized (#18274).
