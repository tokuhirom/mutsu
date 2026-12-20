# `Num` against `Int` comparisons skip the numeric bridge

`==`, `<`, `<=`, `>` and `>=` already compared two `Int`s or two `Num`s
directly, but a mixed pair (`$t == 0` with `$t` a `Num`, `$x < @knots[$mid]`
with an `Int` on one side) went through the full generic path: user-candidate
lookup, type-object and string checks, the numeric bridge, about 3.8k
instructions per comparison. A plain `Num` and a plain `Int` now compare as
two `Num`s right away, which is what the generic path computes.

Arithmetic with a `Num` operand also no longer reads `$*RAT-OVERFLOW`: its
result is a `Num`, never a Rat that could overflow.

Measured on Math::Splines' `div-z` and knot-span search (Anton's Quantile
benchmark).
