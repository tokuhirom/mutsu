# A closure's `Mu`-typed parameters take the light bind

A pointy block or anonymous sub whose parameters are declared `Mu $x`
(`LeftistHeap`'s comparator wrappers, `-> Mu $x, Mu $y --> Bool:D { ... }`)
fell off the light closure bind into the general signature binder, ~12k
instructions per call against ~4k for the same block written `-> $x, $y`.
`Mu` admits every value without a check, coercion or autothreading, so the
light bind now serves such a parameter too and records the `Mu` container
constraint as the binder does. A `-> Mu $a, Mu $b { True }` call went from
2.75us to 0.48us.

The type-name resolver also settles a core type spelling (`Bool:D`, `Int`)
right after its package-alias probe instead of running the lexical and alias
probes that could only answer "no", which a `--> Bool:D` return check paid
twice per call.

Measured on the Raku-Application-Benchmarks Grid-graph-shortest-path workload
(#21074), whose A* search runs on a `LeftistHeap`: 3000 heap pushes went from
1.96s to 1.77s and 3000 pops from 1.86s to 1.60s.
