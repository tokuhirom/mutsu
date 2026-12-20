# A modifier on the next line still belongs to a prefix's operand

`given gather take 1⏎for 1 { .say }` (and the same with `do`, or under `for`
and `if`) failed with "Two terms in a row" or "Missing block": the operand of
a statement prefix such as `gather` or `do` only took a statement modifier on
its own line. In Raku a line break ends a statement only after a block's
closing `}`, so the modifier now binds to the operand across the line break,
as in rakudo (#22871, reported by kfly8 from exercism's
variable-length-quantity solution).
