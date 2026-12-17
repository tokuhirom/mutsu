# `Int / Int` honors `$*RAT-OVERFLOW = FatRat`

A division of two Ints whose reduced denominator does not fit 64 bits, such
as `1 / 10 ** 405`, degraded to a `Num` even under
`$*RAT-OVERFLOW = FatRat`; only operations with a Rat operand consulted the
dynamic. The `/` opcode now resolves it when an operand is a BigInt too (an
i64 divisor cannot overflow the denominator, so plain `Int / Int` costs
nothing extra), and the quotient is a FatRat as in rakudo.

Raku++'s `pi.raku` benchmark kernel, which the daily rakupp-suite bench runs
with `-MRatFat`, set its epsilon this way: it became `0e0`, the series
stopped when a term underflowed a Num, and every digit after about the 320th
was wrong. It now prints the same 1000 digits as rakudo (#22466).
