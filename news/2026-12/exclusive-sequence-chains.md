# `1 ^... 3 ^... 1` is one sequence

`^...`, `...^` and `^...^` chain with themselves as `...` does:
`(1 ^... 3 ^... 1)` is `(2 3 2 1)`. The second operator used to be a syntax
error or was applied to the finished first sequence. The chain is one call of
the operator, so a declared `infix:<^...>` gets every operand, and
`infix:<^...>(1, 3, 1)`, `[^...] 1, 3, 1` and the spellings with `…` agree.
`(1 ... 3, 5 ...^ 7)`, which mixes two operators, is refused.

A zip or a cross with a sequence operator hands it each row as one argument, as
Rakudo does: `(1 Z... 3)` is `((1 3))`.
