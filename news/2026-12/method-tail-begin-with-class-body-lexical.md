# A method ending in `BEGIN` answers its value when the class body has a `my`

`class C { my $cv; method get { BEGIN { 42 } } }; say C.get` printed `Nil`
and now prints `42`, as rakudo does (#20022).

A class body with a run-time part (here the `my $cv`) is composed at parse time,
and the unit then runs that part where the declaration stands. Its methods kept
the bodies the parse-time compose built. In those bodies the `BEGIN`, which had
already run, answered `Nil`. Such a class now takes the method bodies the unit
compiled, as a class with no run-time part already did. In those bodies the
`BEGIN` reads its stored value.
