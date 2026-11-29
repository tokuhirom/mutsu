# `Dog.new(name => "Rex", legs => 4)` constructs without building Pairs

Since #19521 a method call site passes a literal-keyed named argument whose
value is a literal, an infix expression or a string interpolation
out-of-band: the value alone is on the stack and `(position, key)` is in the
site's `NamedArgsSpec`. The site still built the Pairs at its entry, because
every lane behind it read named arguments as Pairs.

A `CallMethodMut` site whose every argument is such a value, calling `.new`
on a type object, now first asks the construction lane's Pair-free entry
(`try_ctor_lane_kv`, #19553) with the spec's keys and the values where they
lie on the stack. The lane answers only for a class it already holds whose
construction the construction kernel expresses (no `BUILD`/`TWEAK`, no value
the kernel refuses); then the call is the construction, and no Pair is
allocated or dropped. Otherwise nothing has changed and the site builds the
Pairs and runs as before.

Callgrind, `BENCH_DET=1`: `benchmarks/bench-class.raku` went from
373,680,934 to 318,134,572 instructions (-14.9%); `method-call` and
`bench-ctor`, whose constructor calls pass a variable or reach a user `new`,
are unchanged.
