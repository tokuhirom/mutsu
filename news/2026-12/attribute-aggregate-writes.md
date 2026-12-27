# Loops and hypers over an attribute write the attribute

`for @!a { $_++ }`, `@!a»++`, `$_++ for %!h.values`, `with $!l[0] { $_ = 7 }`
and `first({ $_ = 7 }, @!a)` in a method wrote a copy, and the change was lost.
They now write the attribute. `($.s, 2)[0] = 7` and `\($.s)` hold the container
of an `is rw` attribute.

`@.a ~= "x"`, `%.h ,= (c => 3)`, `temp @.a = 7` and `let %.h = ...` stopped with
an error; they now assign through the accessor.

A `*@p` parameter that is given `%h<k>` can be written (`@p[0] = 7`).
`$pair.value = 7` on a Pair that holds a Hash or a typed Array runs the checks
that `%h = 7` and `@a = ...` run, instead of storing a broken value.
