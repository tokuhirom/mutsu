# Assigning a Seq to an `@` variable copies its elements once

`my @d = @arr.map(* * 2)` builds the Seq's element list and stores it in the
new array. The `Seq` arm of `coerce_to_array_inner` built that list
(`value_to_list`), then copied it again (`.to_vec()`) and dropped the first
copy, which cost one extra pass, allocation and free per assignment.

It now rewrites only the element containers it must decontainerize, in place,
and moves the list into the array.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| 10,000 pushes, then `my @d = @arr.map(* * 2)` | 15,917,556 Ir, 2,341,124 bytes allocated | 15,594,525 Ir, 2,259,999 bytes allocated |
| `benchmarks/bench-array.raku`, one warm workload (3 runs − 1 run, halved) | 35.9M Ir | 35.1M Ir (-2.2%) |
