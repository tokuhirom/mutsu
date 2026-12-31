# `R` and hyper forms keep the level of an operator declared `is tighter`

With `sub infix:<op>(...) is tighter(&infix:<+>)`, `1 + 1 Rop 2 + 1` is
`1 + (1 Rop 2) + 1`, as in Rakudo, and `1 + (1, 2) »op» 2` is
`1 + ((1, 2) »op» 2)`. The same holds for `is looser`. Before, both forms were
read as looser than every built-in operator, or refused (#25830).
