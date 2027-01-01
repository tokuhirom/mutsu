# A method mixed into an array answers through `$l` and `\l` too

`@m does R; sub f($l) { $l.sort }; f(@m)` ran the built-in `sort` where the role
`R` declares one of its own, and so did `Str`, `Bool`, `Int`, `Numeric`, `fmt`,
`cache` and `contains`, on arrays and hashes: a routine that the typed tier
compiled did not ask for the roles of the aggregate (#26089).

Found beside it: a mixed-in `push` was ignored on an array that a scalar holds
too, a mixed-in `Slip` on an `@` variable, and a mixed-in `splice` of a hash or a
number was refused.
