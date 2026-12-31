# `R` and hyper forms keep the level of an operator declared `is tighter`

With `sub infix:<op>(...) is tighter(&infix:<+>)`, `1 + 1 Rop 2 + 1` is
`1 + (1 Rop 2) + 1`, as in Rakudo, and `1 + (1, 2) »op» 2` is
`1 + ((1, 2) »op» 2)`. The same holds for `is looser`. Before, both forms were
read as looser than every built-in operator, or refused (#25830).

A chain of an operator declared `is assoc<chain>` answers what its last pair
answered, not a `Bool`: `1 op 2 op 3` is `2 op 3` when `1 op 2` is true. Under
`R` it is no chain, `3 op (2 op 1)`. Two `R` leave an operator as it is:
`10 - 2 RR- 3` is 5.
