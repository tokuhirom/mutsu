# `cas` checks the type and resets on `Nil` as an assignment does

`cas $!i, { 'x' }` stored a Str into a `has Int $!i`, and so did a `cas` in a
closure over a typed variable. Both are refused now, `where` clauses included.
A `Nil` resets the variable, attribute or element to its default (`is default`
or the type object) where it used to be ignored or stored. `cas` on an
attribute no longer copies the method's variables around the block, which
makes it faster (#11482).

A method of a parent class now checks `$!q = 5` against the parent's own
declaration when a subclass declares another `$!q` with a different type.
