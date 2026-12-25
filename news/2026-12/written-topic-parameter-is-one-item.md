# A `$_` written as a parameter holds a list as one item

`sub f($_) { … }`, `-> $_ { … }`, `my $_ = (1,2)`, and the parameter of
`given [1,2] -> $x`, `if`, `with`, `while` and `for` now itemize a list, as any
other `$` parameter does: `[$_].elems` is 1. Before, only parameters with
another name did, and a literal array given to a pointy block was spread
(#24172).
