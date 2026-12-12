# `.does` with a string or an enum value asks about its type

`Mu.does` with a value as its argument asks about that value's type, as in
rakudo. A string no longer names a role or class: `(42 but R).does("R")` and
`42.does("Int")` are `False` (the argument is a `Str`), and `"x".does("y")` is
`True`. An enum value mixed in with `but` makes the value answer it through
the enum-named accessor, but it does not do the enum's type, so
`(7 but Red).does(Red)` and `(7 but Red).does(Color)` are `False` (#20631).
