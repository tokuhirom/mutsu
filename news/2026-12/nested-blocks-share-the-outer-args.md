# A block inside a control block reads the `@_` around it

Rakudo declares the implicit `@_` of a block at the first place that uses one, and every block after that place reads the same array: `if 5 { @_; if 6 { say @_ } }` says `[5]`. mutsu did this in routines and `for` loops. The blocks of `if`, `else`, `while` and `given` bound their `@_` without declaring it, so an inner block took its own argument (`[6]`), and an inner `do`, `try` or pointy block was refused (#24021).

`begin_own_args` in the compiler now gives such a block a slot named `@_`, and `end_own_args` names the outer one again. An assignment to `@_` counts as a use as well.
