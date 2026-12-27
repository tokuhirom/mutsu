# A loop over an attribute writes the attribute

`for $!s -> \e { e = 3 }` and `for $!s <-> $e { $e = 3 }` changed a copy of the
attribute: the store was lost. The parameter is now bound to the attribute's own
container, with its type and its default.

`for $.s { ... }` loops over the item `$(self.s)`. A store in the loop reaches an
`is rw` attribute only; `for $.s { $_ = 3 }` used to change a read-only one.

`$OUR::x` as an argument, as the source of `:=` or on the left of `~~ s///` is
the variable of the package it is written in. `inc($OUR::x)` with an `is rw`
parameter did not change it.
