# A parameter takes more than one `where` clause

`sub f($x where * > 1 where * < 5) { ... }` was a syntax error. A value now has
to pass every clause, in the order they are written. The same holds for
parameters of pointy blocks and for the variables of `my ($a where ..., $b)`.
