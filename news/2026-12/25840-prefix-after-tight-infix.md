# A prefix operator may follow an operator declared tighter than `**`

With `sub infix:<op>(...) is tighter(&infix:<**>)`, `1 op -2`, `1 op !$x` and
`1 op ++$i` parse, as in Rakudo, also with `R`, `RR` and the hyper forms. They
were syntax errors.

`1 RRop 2 RRop 3` groups to the left when `op` is declared
`is equiv(&infix:<**>)`, as `1 op 2 op 3` does.
