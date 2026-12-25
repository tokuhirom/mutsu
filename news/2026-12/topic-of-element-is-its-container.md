# `given @g[1]` and `if … -> \w` hand out the container

Inside `given @g[1] { $_ = 5; … }` the array kept its old value until the block ended, a write to `@g[1]`
did not show in `$_`, and a closure or a `:=` over `$_` got a container of its own. The topic now is the
element's container while the block runs, for `given`, `with` and their `do` forms (#24058).

A raw or `rw` parameter of `if`, `elsif`, `else` and `unless` (`if @g[1] -> \w { w = 5 }`,
`else -> \w { … }`) is bound to the condition's container too, instead of a copy of its value.
