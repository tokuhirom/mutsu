# An anonymous sub's nested `return` wins over its definite return value

`my &f = sub ($x --> False) { if $x { return True } }` answered `False` for
`f(1)`. A named sub with the same body returned `True`, as rakudo does: a
`return` nested in a block passes rakudo's compile-time check and returns its
own argument, and only a body that falls off its end answers the definite
value. The closure call path folded the explicit return into an ordinary
result before the definite value was applied. Getopt::Advance's
`&!is-next-arg-available = sub (Parser $parser --> False) { ... return True }`
therefore never let `-count 42` consume its value (#20536).
