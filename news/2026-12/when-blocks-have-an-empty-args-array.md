# A `when` block has an empty `@_` of its own

`sub f { given 5 { when 5 { @_.push(3) } }; @_ }; f(1, 2)` gave `[1 2 3]`: the
block of a `when` used the `@_` of the code around it. It is called without
arguments, so its `@_` is now an empty array that is gone when the clause ends,
as in Rakudo.

A closure or block that follows a nested block with an `@_` also gets its own
`@_` again; it read the one of the enclosing block.
