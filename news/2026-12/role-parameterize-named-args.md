# `.^parameterize` passes its named arguments to a role

`R.^parameterize(...)` dropped every named argument before parameterizing a
role, so `role C[*%rest]` got an empty `%rest` from `C.^parameterize(:x(1))`
and `role E[:$k]` never saw `:k`. The named arguments now reach the role as
`Pair` arguments, exactly as the postcircumfix form `C[:x(1)]` passes them
(#21608). Trait::Traced builds its `Container[*%rest]` this way.
