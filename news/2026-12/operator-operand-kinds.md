# Operators with rare kinds of operands

Every infix operator was run over 40 × 40 kinds of operands and compared with
rakudo.

- `$bag ~~ (a => 2)` looks the key up; it died with "No such method 'a'".
- `(a => 1) ~~ /1/` matches the key only.
- `10**30 / 0` is a `Rational` that dies when it is read, as `5 / 0` is.
- `(1|2) Z+ "abc"` answered `any(1, 2)`; it reports that `"abc"` is no number.
- `5 x slip(1, 2)` repeats twice, not zero times.
- `"abc" ~| Str` used the text `(Str)`, and an object with its own `Str` was
  not asked for it. The same goes for `~&` and `~^`, and under `Z`, `X`, `»«`
  and `[ ]`.
- `(any((1, 2), 3),)` is shown as `(any((1 2), 3))`, not `(any(1 2, 3))`.
- An object in a junction in a list is shown by its own `gist`, and a `Failure`
  there is thrown.
- `Duration.new(10**20)` was shown as `9223372036854775807`.
