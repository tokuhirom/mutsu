# Declarations under a statement modifier, and the variables a scope declares later

`my $x := $_ for 5` keeps its value for the statements that follow, and so do the `@`, `%` and
`&` forms and the ones under `given`, `with` and `if`. In `(my $x = $_ for 5, 6)` each pass
answers the one variable, so the list is `(6 6)`.

`MY::`, `OUTER::` and `LEXICAL::` list a variable from the start of its scope, with the default
of its type until the declaration has run. A bare type capture (`my (::T, $x) = 1, 2`) takes no
value of an assigned list.

`undefine $_` writes to the element a loop or a `given` stands on, or refuses an immutable
value; `undefine $x` of a scalar that holds an Array or a Hash leaves `Empty`; and a routine
that does nothing but `undefine` its parameter no longer skips the call. `Nil` assigned through
`sub f(\x)` to the caller's `$_` leaves `Any`. (#25198)
