# TRIR inlines callees up to 32 ops

ADR-8673 D2 splices a small statically linked TRIR callee into its caller
instead of calling it. The budget was 24 ops. JSON::Fast's `parse-string`,
which runs for every object key and every string value, compiles to 31 ops,
so it stayed a `CallTr`. Each of those calls cost about 900 instructions for
the frame, argument binding, free-variable seeding and routine boundary.

With a budget of 32, `parse-string` is inlined into both `parse-obj` and
`parse-thing`. On `bench-json-fast-decode` (callgrind, `BENCH_DET=1`),
`exec_trir_inner_call` falls from 14.1M to 0.5M instructions, and the run from
902.3M to 880.2M (-2.5%). `bench-json-fast-encode` is unchanged to slightly
lower.

`t/fixtures/trir-inline.raku` gains a mid-size callee of that shape, with a
generic call of its own. Like every other line of that fixture, it must print
the same with inlining on, with inlining off and with TRIR off. Refs #8673.
