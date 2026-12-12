# `my $x = ::('Nil')` resets `$x` to `Any`

The indirect lookup `::('Nil')` answered the `Nil` type object as a package,
which an assignment stored as a value: `my $x = ::('Nil'); $x.WHAT` was
`(Nil)` where rakudo gives `(Any)` (#21198). `Nil` is its own type object, so
the lookup now answers the same `Nil` the bareword is, as it already did for
`IterationEnd`, and an assignment resets the container to its default.
