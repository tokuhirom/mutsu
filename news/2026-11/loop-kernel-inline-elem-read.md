# A loop kernel reads an array element without a call

Inside a loop kernel, `@a[$i]` on an array the loop only reads went through
an element view resolved once at entry (#19456). The kernel still called a
helper, `kernel_elem_read_{int,num}_view`, for every read, about 23
instructions each.

The JIT now emits the read inline:
1. load the view's slot, and bail unless it is this array's;
2. check the index against the view's length as an unsigned compare, so a
   negative index is out of range too;
3. load the element's NaN-boxed word;
4. test its page, then decode the Int or Num.

Each failed check bails the iteration, exactly where the helper declined, and
the generic loop reruns it. That covers an out-of-range index, a big `Int`, a
`Str`, a `Num` in an `Int` read and an element container.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| `benchmarks/bench-threads-serial.raku`, one warm workload (3 runs − 1 run, halved) | 25.49M Ir | 22.29M Ir (-12.6%) |
| `benchmarks/bench-threads-serial.raku` | 44,306,129 Ir | 41,086,944 Ir |
| `benchmarks/bench-index-read.raku` | 102,355,086 Ir | 98,515,417 Ir |
