# A call that passes named arguments to a `*%o` costs a third as much

`sub f($a, *%o)` called as `f(1, x => 2)` now binds on the light call path.
A named argument that is a variable (`f(:$x)`) still takes the general binder,
because `%o<x>` then is that variable.

Also fixed: a sub with an array and a named parameter (`sub f(@a, :$x)`) that
had been called with an Array died with "Too many positionals passed" when the
next call passed a `Seq` or a `Range`.
