# A closed integer `.grep` test runs as a native kernel; kernels learn `%%` and `%`

`@arr.grep(* %% 2)` ran its callback's compiled body through the interpreter
once per element, about 2,000 instructions an element.

The map callback kernels (`vm_map_kernel`) now serve the grep loop too. A
predicate body may end in a comparison as well as in an `Int`: the kernel
returns 0 or 1, and the loop keeps the element when the value is non-zero,
which is also how the body's `Int` or `Bool` value tests. A comparison-valued
kernel is never used by a `.map`, whose values would be `Bool`s.

The sub kernels' closed op list (ADR-19288) gains two operators, which subs
can now use as well:

- `%%`: a zero divisor or `i64::MIN %% -1` bails to the generic path, which
  answers the `Failure` or `True`;
- `%` on `Int`s: Raku's floored modulo, lowered like `mod`.

Grep still promotes the matched source slots to shared element containers, so
the result keeps aliasing the source.

callgrind, profiling build, JIT on, `BENCH_DET=1`:

| file | before | after |
|---|---:|---:|
| `benchmarks/bench-array.raku` | 83,568,101 Ir | 71,265,659 Ir (-14.7%) |
| 10,000 × `my @e = @arr.grep(* %% 2)` | 53,013,832 Ir | 40,715,750 Ir |
