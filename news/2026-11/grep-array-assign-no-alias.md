# `my @e = @a.grep(...)` no longer turns `@a`'s matches into containers

`@a.grep(...)` hands its matches out as the source's own element containers,
so a loop like `for @a.grep(...) { $_++ }` writes through to `@a`. To do that,
the pull promotes every matched slot of `@a` to a shared element cell, and the
grep result is built from those cells. That promotion is wasted when the
consumer is an `@`/`%` assignment, which copies the values out. `@a` was also
left holding a cell for every match, so later reads, sorts and drops paid for
them too.

Now an `@`/`%` assignment that holds the only reference to a not-yet-pulled
array grep switches it to a value grep before reifying. The check covers both
the Seq body and any `.list`/`.cache` view sharing its core. The new mode,
`MapGrepMode::GrepArrayValues`, skips the promotion but still publishes the
callback's own writes to `@a`. A grep held anywhere else, such as in a `$`
variable or a `.cache` view, keeps aliasing as before.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| 10,000 pushes, then `my @e = @arr.grep(* %% 2)` | 23,976,085 Ir, 9,774 allocations | 15,275,701 Ir, 4,775 allocations |
| `benchmarks/bench-array.raku` | 54,710,082 Ir, 20,214 allocations | 36,132,387 Ir, 15,204 allocations (-34%) |
