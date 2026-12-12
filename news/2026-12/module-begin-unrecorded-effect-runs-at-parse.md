# A module BEGIN with an effect the cache cannot record runs at the parse too

Until now, a module `BEGIN` whose body did more than assign plain variables
waited for the module's prologue on every load: `%h<k> = ...`, a method call,
a `my` inside the block. The precompilation entry records only the values a
parse-time `BEGIN` leaves in the module's variables. A cache hit would have
missed anything else.

Under ADR-21056 amendment A2 such a `BEGIN` runs at the module's parse, in
source order with the module's `use`s. The tree keeps two forms of it
(`Stmt::BeginRanAtParse`): the replay of its parse-time run, which only the
parsing process holds, and its body as written. The parsing load compiles the
replay and caches no bytecode. The next load compiles the cached tree, whose
`BEGIN` runs again in the prologue, and caches that. A replay-safe `BEGIN`
beside it still runs only once. A load from the cache keeps every effect, so
the run count per load is what it was. Only the order on the compiling load
changes, and it now matches rakudo. Divergence C9 in
`docs/rakudo-divergences.md` now describes the narrower gap.
