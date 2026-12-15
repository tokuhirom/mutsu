# A routine's `:=` of a package-body lexical keeps it readonly for the body

`package R { my $r = 1; BEGIN { 1 }; our sub f { $r := 7 }; f(); $r = 2; say $r }`
printed `7`, where rakudo dies with `Cannot assign to an immutable value`. The
routine's rebind seated a readonly binding cell in the package store, but the
body's split run-time part also holds the name in a slot of its own, which
still held the old plain value: the readonly check before the store found
nothing to refuse, and the assignment was lost.

An assignment to a package-block lexical whose store holds a readonly binding
now raises the binding's error, as a direct assignment through the cell
would (#22353).
