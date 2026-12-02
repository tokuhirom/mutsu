# `+<` and `+>` on two Ints skip the operand coercion

`$a +< $b` and `$a +> $b` with two plain Ints still ran the full operand
preamble on every call:
- the probe for a non-numeric `Str` operand, whose `Failure` the operator
  must return, including a class-name comparison for a `Match` operand;
- the `Int` coercion of each operand;
- the shift-count conversion.

`+&`, `+|` and `+^` had a fast path for two plain Ints, and the shifts now
have the same one. The shared `Str`-operand probe also answers `None` straight
from the tag for an `Int` or a `Num`.

`bench-ripemd-rounds` (eight shifts per reduce step) does 1.3% fewer
instructions. Every other operand shape takes the old path unchanged: a
BigInt, a Num, a numeric or non-numeric Str, a negative count. #19686.
