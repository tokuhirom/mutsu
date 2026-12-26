# An `is copy` parameter checks its nominal type

`sub f(UInt $x is copy) { $x -= 5 }` works as in Rakudo: a `subset` and a `:D`
are asked of the argument, and the parameter's own container has the type they
refine. `$x.VAR.of` answers that type, and `$x = Nil` resets to it.
