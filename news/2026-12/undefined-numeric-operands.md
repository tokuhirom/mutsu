# Undefined operands of the numeric operators and methods follow Rakudo

A type object, `Any` or `Nil` handed to a numeric operator, reduction or method
now gets Rakudo's answer: a warning and `0`, or the exception Rakudo raises
(#23106).

- `gcd`, `lcm`, `mod`, `div`, `%%`, `+&`, `+|`, `+^`, `+<`, `+>` and `<=>` warn
  "Use of uninitialized value" with the variable's name. A `Mu` operand is
  `X::Multi::NoMatch`.
- A compound assignment to an undefined variable starts from the operator's own
  value: `my $x; $x +&= 4` is 4, and `+<=`, `+>=`, `%%=` and `x=` die with
  `X::NoZeroArgMeaning`.
- `[+]`, `.sum`, `min`, `max` and `minmax` count or skip an undefined element as
  Rakudo does; `[minmax] 3` is `3..3`, and `[div]` needs two values.
- `Int.sin`, `Num.sqrt`, `Rat.Int`, `chr(Int)` and the like die with Rakudo's
  exception. They used to answer for a zero.
- `Int %% 2` and `Int max 1` parse as the infix after a type name.
- Complex arithmetic keeps the sign of a zero imaginary part, a zero `Complex`
  divisor gives `NaN+NaN\i`, and `0.log(2)` is `-Inf`.
