# `.base` reads its digits like Rakudo, and texts are read as numbers in more places

- `3.7.base(3, "2")` works: a `Rat`, `FatRat` or `Num` takes any value as its number of digits. Without
  one, a denominator past `$radix ** 6` gives one more digit, so `0.00001.base(2)` ends in `11`.
- `(1/0) % 2`, `(1/0) +& 3`, `gcd`, `lcm` and the other integer operators refuse a number over zero with
  `X::Numeric::DivideByZero`. `%` crashed the interpreter and the others gave a wrong number.
- `"0b1000001".chrs` is `A`. A text was read as 0 unless it was plain decimal digits.
- In a `Version`, `_` is a letter (`Version.new("1__0").parts` is `(1, "__", 0)`), digits of any script are
  numbers, and a text without a part, such as `"+"`, is the empty version.
- `sprintf("%a", "abc")` throws, and `.fmt($format, $separator)` of `Nil` or a type object is no match.
