# A closure created in a sub no longer copies the program scope's names

A closure captures the tiers of the frame that creates it, down to the program scope at the
bottom of the chain (`Env::layered_capture`). A wide tier (32 keys or more) is shared through a
memoized layer of its system names, but a narrower one was copied name by name into the
closure's own map. The program scope is narrow in most programs, so every closure created in a
sub copied all of its system names: package names, `$?FILE`, `$=pod`, and whatever a `use` left
there. After `use Test` that was eight names per closure instead of four, and one of them, a
sigilless-alias key, also made the new tier index itself (#7565).

The program-scope tail is now always layered. Its memo survives the per-iteration write of `$_`
(a volatile name, which the memo records by presence only), so the layer costs one `Arc` bump.
It is the last tier of the chain, so no copied name can sit below it and outrank it. Lookup
precedence does not change: a program-scope class or constant that shadows a built-in enum name is
still what the closure sees (`t/routines/closure/closure-in-sub-sees-program-scope-names.t`).

On #7565's loop (callgrind slope over 200 → 1,000 iterations, `MUTSU_JIT=off MUTSU_GC=off`,
profiling build), the import-free floor goes from 45,550 to 45,316 Ir per iteration, and with
`use Test` from 52,484 to 49,326. The `use Test` tax drops from 6,934 to 4,010 Ir per iteration,
from 15.2% to 8.9% of the floor. The goal is 3%, so the issue stays open.

Whole benchmarks, callgrind, `MUTSU_JIT=off`, warm cache, profiling build:

| benchmark | before | after | |
| --- | ---: | ---: | ---: |
| `bench-ctor` | 524,822,291 | 516,736,472 | -1.54% |
| `bench-json-fast` | 488,515,400 | 488,886,665 | +0.08% |
| `bench-yaml-parse` | 422,751,142 | 422,656,088 | -0.02% |
| `bench-grammar-parse` | 212,189,779 | 211,838,425 | -0.17% |
