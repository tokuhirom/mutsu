# A lazy array reads a Rat index and zips by its elements again

Math::Sequences' `t/OEIS.rakutest` went from green to partial when `@` arrays
started keeping a lazy source as their tail (ADR-19760 S2). Two readers of a
lazy-tailed `Array` were not tail-aware:

- **A numeric subscript.** `@a[1.5]`, `@a[($n - 1) / 2 - 1]`: the bound a
  subscript reifies to was only known for an `Int` index, so a `Rat` or `Num`
  forced the whole (infinite) array and died with "Cannot coerce an infinite
  lazy list to a strict list". A numeric index now truncates as the
  subscript itself does, and a negative one reifies nothing.
- **`Z`, `X`, `zip()` and `roundrobin()`.** They read the array's reified
  prefix only, which is empty right after `my @b = 2, 2, ... *`, so
  `@b Z/ (0..*).map(...)` produced no rows. They now read the array's
  elements through its lazy view.

Every OEIS case in the distribution passes again (#20142).
