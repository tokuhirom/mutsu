# Callbacks that store into an outer variable no longer all answer the last value

`(1, 2, 3).map(-> $x is copy { $k = $x })` answered `(3, 3, 3)` when the
block's signature was more than plain names (a type constraint, a destructuring
pattern, `is copy`, an optional or slurpy parameter): each result was the
variable `$k` itself, read after the last call. `.sort` with such a key,
`>>.&({ $k = $_ })` and `.categorize` had the same problem.
