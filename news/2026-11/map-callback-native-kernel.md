# A closed integer `.map` callback runs as a native kernel

`@arr.map(* * 2)` ran its callback's compiled body through the interpreter
once per element. That held even after the topic slot (#19360, #19387,
#19434) removed the env binding: about 1,600 instructions an element.

When an inline map loop's callback reads its topic only from its topic slot
and its body is a closed integer expression over that topic, the body is now
compiled by the sub-kernel lowering (ADR-19288) into one native
`fn(ctx, topic) -> i64`. Examples are `* * 2`, `{ $_ + 1 }`,
`{ ($_ * 3) div 2 }`, and a conditional on comparisons. The loop calls it for
each element that is a plain `Int`. An overflow or a zero divisor bails, and
that element, like any non-`Int` one, runs the body as before, which raises,
promotes to a big `Int`, or answers the `Str`/`Rat` arithmetic.

The admission is the sub kernels' closed op list, so a body that calls
anything, reads another variable, uses a phaser, or is not integer arithmetic
is never compiled. A user infix operator turns it off. The kernel is compiled
once the callback's loops have seen 256 elements, and cached on the
recompiled body's chunk.

callgrind, profiling build, JIT on, `BENCH_DET=1` (the same binary with
`MUTSU_KERNEL=off` as the baseline):

| file | kernel off | kernel on |
|---|---:|---:|
| `benchmarks/bench-array.raku` | 94,179,454 Ir | 83,571,256 Ir (-11.3%) |
| 10,000 × `my @d = @arr.map(* * 2)` | 43,315,849 Ir | 32,659,580 Ir |
