# The order of a declared signature is checked at compile time

`my (*@a, $d) = LIST`, `my (:$a, $b) = LIST` and `my ($a?, $b) := LIST` are
refused with `X::Parameter::WrongOrder` before the program runs, as the same
signature of a routine is, and so are the nested signatures of a declaration.
An unknown trait on a nested element (`my ($a, [$b is default(7)]) = …`) is
refused too. The message names the last parameter that closed the list:
`sub f(*@a, :$c, $d)` says "after named parameters".

`[$a, $b] = LIST` assigns to the array it composes; it was an internal error.
