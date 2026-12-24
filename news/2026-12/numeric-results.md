# Numeric results past 64 bits and with Complex operands

- `sqrt(2**64)` is `4294967296` instead of `NaN`.
- `Int.new($x)` is `$x.Int`: a big number keeps its value, an object's own
  `.Int` is called, and a value without one is an error. A subclass of `Int`
  boxes the same number.
- An `Int` to the power of a `Num` is a `Num`: `3 ** 2e0` is `9e0`.
- `2e20.narrow` is exact, and a superscript exponent of any length compiles.
- A `Rat` or `FatRat` made from `-2**63` no longer panics.
- `.polymod` of a `Rat` accepts `Num` divisors, and a divisor equal to 1 of any
  numeric type ends it.
- `log` with a `Complex` operand is `Complex`, and `=~=` treats a `Complex` whose
  imaginary part is negligible beside its real part as equal to the real number.
- `"3"\i` reads its string as a number, and a string that is no number fails.
- The type object of a class that does `Rational[Int, Int]` is `False`.
