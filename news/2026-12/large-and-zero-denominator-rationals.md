# Large FatRats, zero-denominator Rationals and exception methods answer as in Rakudo

- A `FatRat` too large for a machine word prints as `FatRat.new(…)`, and `.base` and
  `.base-repeating` of such a number give exact digits.
- `(1/0).uc`, `.chars`, `.words`, `.fmt` and the other methods that read text die with
  "Attempt to divide 1 by zero when coercing Rational to Str" instead of reading `Inf`.
  `'x' x 1/0` dies as well, `0/0` smartmatches `NaN`, and the Failure of `.floor`, `.truncate`
  and `.Int` names the method.
- `<1e3>.abs` is a `Num`, `Num.WHICH` prints the number as Rakudo does, and
  `uniprop('ccc')` gives the combining class as a number.
- An exception other than an `X::AdHoc` no longer turns into a number, and `Exception` has
  `.vault-backtrace` and `.is-compile-time`.

#25042
