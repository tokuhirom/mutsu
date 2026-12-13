# `.^parameterize` passes named arguments to a role

`R.^parameterize(:x(1))` dropped every named argument, so a role declared
`R[*%rest]` or `R[:$n]` saw an empty `%rest` or an undefined `$n`, while
`R[:x(1)]` worked. Named arguments now bind the role's named parameters
through `.^parameterize` as well, which `Trait::Traced` relies on (#21608).
