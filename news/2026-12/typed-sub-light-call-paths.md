# A sub with a user-type return type takes the light call paths

The positional-light and named-light call paths served a sub with parameters
only when its return type was a core type the tag check answers (`--> Int`,
`--> Str:D`) or a definite constant (`--> Nil`). Any other return type
(`sub f($x --> Foo)`, `--> Array[Int]`, a subset or an enum) sent every call
to the full call path, about 6.5x the cost of the same sub without it.

ADR-21102 §2.5 lets those paths admit a return type that names nothing an
activation binds. The spec is resolved through the routine's per-generation
cache while the callee's package and env are still current, and the result
is finished as the full path finishes it: a `fail` passes its Failure, an
explicit `return` reaches the check with its origin, a returned `Proxy` is
FETCHed once, and a definite spec yields its value. The cache entry now also
hands out the spec's definiteness, so the check no longer re-probes it, and
the set of user-declared class names hashes with FxHash.

`sub f($x --> Foo) { $x }` went from 29.5k to 10.4k instructions per call
(release, callgrind). The same sub without a return type still runs in TRIR
at 4.3k; admitting typed subs to TRIR is the remaining step (#22234).
