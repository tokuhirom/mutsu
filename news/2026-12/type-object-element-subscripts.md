# Subscripts of a type object read from an element or a block

`%m<a>[0]` of a `Map`, `@_[0][0]`, an element of a slurpy filled from a bare
type object, `(do if ... { Int })[0]` and `(try Int)[0]` now answer the type
object itself, as in Rakudo, instead of `Any`. `Hash[Int]<a>` answers `Int`,
the value type, for a single key and for each key of a slice (#23190).
