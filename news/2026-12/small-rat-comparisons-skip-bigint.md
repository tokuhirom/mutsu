# Comparing a Rat with an Int or a Rat no longer goes through big integers

`==`, `<`, `<=`, `>` and `>=` on a `Rat` against an `Int` or another `Rat` converted both operands
to big-integer fractions and reduced them by a gcd before comparing, about 1.7k instructions for a
`$t == 0` test on a Rat. Two plain operands now compare exactly by cross-multiplying their parts in
128-bit integers; a Rat with a zero denominator, a junction or a user operator candidate still takes
the general path. Math::Splines' `div-z` (`$t == 0 ?? 0 !! $s / $t`) runs this on every basis term.
