# An element store reads the old element's kind from its tag

An `Int`/`Num` element store compiled by the JIT (`@slots[$i] = $v`) spent
about 390 instructions per store in `bench-threads-serial`. Three of its
costs did no useful work:

- deciding whether the destination slot may be overwritten in place built a
  full `ValueView` of the old element, only to test whether it was a
  container. The NaN-box kind tag answers that in a few masked compares, and
  only a `Pair`, which may be a binding marker, still asks its view;
- the store and its hole bookkeeping each recomputed the array's length,
  which re-checks for native backing;
- `Value::int` went through the generic, out-of-line `NanBox::from_repr`,
  where a 48-bit `Int` is a shift and a mask.

`bench-threads-serial+jit` does 3.5% fewer instructions. `int-arith`,
`bench-index-store+jit` and `word-count` are down 2.4-2.7%, and no benchmark
row is up by 2% or more (`BENCH_DET`, 176 rows). This is the first slice of
#19848, the run-time part of `bench-threads-serial+jit`'s 1.15x against
rakupp.
