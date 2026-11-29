# A topic loop over a range reads `$_` from a slot

A topic `for` whose body might observe the topic's container kept `$_` in
the env only, so every `$_` in its body was a by-name env lookup, and a named
argument built from it (`Point.new(x => $_)`) wrapped it by name. When the
loop iterates a range literal (`^N`, `a..b`, ...), each item is a fresh
immutable value: no alias to a source container exists to observe. Such a
loop now mirrors each item into a fresh slot that the body reads, the
mechanism a frame's own `$_` slot already uses, while the env's `_` stays
bound per item.

The mirror needs the body to leave the topic alone, so it applies only to a
body made of plain statements (no `given`/`with`/nested `for`, no `~~`,
`andthen` or `s///`, no closures, no write, bind or declaration of `$_`)
(`src/compiler/for_topic_mirror.rs`).

A lazily-passed named argument from the topic (`x => $_`, #19529) reads that
slot as it reads the topic's own.

`benchmarks/method-call.raku` (callgrind, profiling build, BENCH_DET): 202.7M
-> 195.8M instructions (-3.4%); per loop iteration 17,921 -> 17,171. Refs
#19293.
