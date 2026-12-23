# Passing a variable by name to a `*%o` takes the light call path too

`f(1, x => $v)` into `sub f($a, *%o)` no longer runs the general binder. `%o<x>`
is still the variable `$v` itself.
A `multi` candidate with a `*%o` still does.
