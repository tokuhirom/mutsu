# A block's `my subset` no longer replaces the program's own `my subset`

With `my subset Pos of Int where * > 0` at the top of a program, a block that
declared its own `my subset Pos` replaced the program's subset for every
check by that spelling: a top-level routine called from the block, and every
check after the block, used the block's predicate. rakudo keeps the block's
subset inside the block. Like a package `subset` (#21848), the program's
`my subset` now keeps the name, and the block reaches its own through its
scoped binding (#22076).
