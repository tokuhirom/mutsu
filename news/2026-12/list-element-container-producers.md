# Accessors and list methods keep the containers of a list's elements

`is rw` accessors, `.sort`, `.deepmap`, `.reverse` and `.kv` hand over the
containers a list holds, as in Rakudo (#23146). `for $o.x, 3 { ... }` writes
`$o.x`, and the bare `3` beside it is refused.
