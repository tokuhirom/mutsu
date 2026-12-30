# `given LIST[0] { $_ = 5 }` is refused

The topic of `given $t[0]`, `with $t[0]` and `... given $t[0]` is the element
itself. When `$t` is a List or a Map, that is a value in no container, and
`$_ = 5`, `$_++`, `$_ += 1` or `s///` now fails with "Cannot assign to an
immutable value", as in Rakudo. Before, the store was silently dropped, or it
changed a List held by an Array. An Array or a Hash inside a List is still
written through the topic, and so is a variable in it (`($x, 2)`).

`OP=` through a name bound to a value (`%h<a> := 1; given %h<a> { $_ += 1 }`)
no longer hangs.
