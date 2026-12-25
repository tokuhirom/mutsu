# `given` and `with` bind the container of their topic

`given $!a { $_++ }` and `with $!a { ... }` write the attribute, and `$_` follows
a write to `$!a` in the block.

A writable parameter is the topic's own container: in
`given $x -> $v is rw { $v = 3; say $x }` the block prints 3, where it printed the
old value until the block ended. The same holds for an element
(`given @a[0] -> $v is rw`), for `with`, for `do given`, and for a sigilless
parameter (`given $x -> \v { v = 3 }`), whose assignment used to die. A topic that
has no container is refused with `X::Parameter::RW`, as in Rakudo.

Binding another name of a variable again (`sub f($p is rw) { $p := 5 }`) no longer
changes the variable when a closure captures it and another block binds it.
