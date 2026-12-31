# Arrays and hashes passed to `\h` parameters

Calling `sub f(\h) { ... }` with an `@` or `%` variable is several times faster,
also when the signature has named parameters (`\h, :$n`, `\h, :&cmp`). `h[0] = b => 5`
on a hash behind such a parameter assigns to the hash through any number of calls,
`(h, 1).flat` flattens it, and an array variable bound to a List
(`my @l := (1, 2)`) stays a List after it was passed to one.
