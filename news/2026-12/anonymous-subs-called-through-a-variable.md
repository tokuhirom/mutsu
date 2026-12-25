# Anonymous subs called through a variable cost about half as much

`my &f = sub ($x) { return $x + 1 }; f(1)` and a named sub called through its
code value now run in the same light call as a pointy block. `return` and
`fail` end the sub there, and its `$_`, `$/` and `$!` stay its own.
