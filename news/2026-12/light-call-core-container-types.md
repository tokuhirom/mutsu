# Subs with `Positional:D`, user-typed or `Real()` parameters are cheap to call

A sub with a parameter typed `Positional`, `Associative`, `List`, `Array` or
`Hash` (with or without `:D`) was bound by the general binder on every call, as
was one that mixed a user-typed positional with named parameters, and one with a
coercing parameter such as `Real() :$value = 1`. These calls now take the light
call paths when the argument's shape answers the type check: a real Array for
`Positional`, a value that already is a `Real` for `Real()`. Any other argument
still goes to the general binder.

A named parameter whose default is an earlier named parameter
(`:$value = 1, :$bottom = $value`) is bound by copying that parameter, as was
already done for an earlier positional one.
