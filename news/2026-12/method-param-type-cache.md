# A method's typed parameters are resolved once per routine

The fast method binder checked each typed parameter on every call by
resolving the written constraint and then rebuilding the type-check memo's
key, which re-reads the scope to confirm the name still means its own type.
For a type a module imported into its compunit lexicals (Graph's `HeapNode`)
that read walks the unit-lexical package chain, about 4.6k instructions per
check.

ADR-22200 extends ADR-21102's per-routine cache to parameters: a method whose
typed parameters name nothing an activation binds (no type capture, no
sigilless parameter, no type-only enum-value parameter) resolves each
constraint and its memo key once per registry generation and owner class, and
the binder probes the memo with the stored key. A debug build cross-checks
every hit against a fresh resolution.

Graph::Grid's a-star search (Grid-graph benchmark, 45x45 minus 30x30 grid)
went from 5.343G to 5.088G instructions, -4.8%.
