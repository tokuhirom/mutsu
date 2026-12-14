# `else -> $y is rw` after `elsif ... -> $q` writes the condition

`if $x { } elsif $x -> $q { } else -> $y is rw { $y = 4 }` died with
"Parameter '$y' expects a writable container": the `else` clause was handed
the `elsif` clause's own `$q`, which holds a copy of the condition's value.
The condition is now bound to a hidden scalar that both clauses read, so the
`else` clause binds the condition's container, as rakudo does (#21208).
