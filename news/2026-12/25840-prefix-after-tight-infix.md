# A prefix operator may follow an operator declared tighter than `**`

With `sub infix:<op>(...) is tighter(&infix:<**>)`, `1 op -2`, `1 op !$x` and
`1 op ++$i` parse, as in Rakudo, also with `R`, `RR` and the hyper forms. They
were syntax errors.
