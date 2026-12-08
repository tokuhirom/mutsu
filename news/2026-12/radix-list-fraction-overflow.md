# Radix lists with an overflowing fraction are Nums

A `:N[...]` radix list with a fractional part (`:N[1, '.', 1]`) always made a
Rat in mutsu, even when the denominator outgrew 64 bits, where rakudo gives a
Num. It now goes through the same overflow rule as Rat arithmetic: a Rat while
the reduced denominator fits 64 bits, a Num past that, or a FatRat when
`$*RAT-OVERFLOW` is `FatRat` (#20501).
