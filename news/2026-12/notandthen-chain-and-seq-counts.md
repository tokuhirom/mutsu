# `notandthen` chains, `mod` by zero and what a `Seq` counts

Several expressions gave a wrong value without an error:

- `$a notandthen $b notandthen $c` tests each value in turn.
- `$x mod 0` throws `X::Numeric::DivideByZero` at once instead of returning a `Failure`.
- `+@a.hyper` and `+@a.race` count the elements, and `+permutations(12)` counts
  without making them.
- `30 ~~ "30.0"` is False: a string on the right compares as a string.
- `@$s` of a `Seq` over an iterator can be read again.

`!div`, `!+` and the like are refused with Rakudo's "Cannot negate div because
multiplicative operators are not iffy enough". `.IO` of a path is that same path.

An array holds a `Seq` over an endless iterator without reading it:
`my @a = Seq.new((1..*).iterator),` shows as `[(...)]`.
