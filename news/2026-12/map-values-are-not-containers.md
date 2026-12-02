# A `for` over a Map's values binds the values, not containers

A `Map`, and a hash that stores bare values (a slurpy `*%_`), has no element
containers. A `for` over its `.values` nevertheless gave the topic a writable
container and wrote the assignment back into the Map, so
`my %h is Map = a=>1; for %h.values { $_ = 5 }` turned the Map into
`Map.new((a => 5))`, and `.VAR.^name` reported `Scalar` (#19816).

The loop already recognized an immutable Map source at run time for its
`is rw` bindings. That check now covers bare-valued hashes too, and for a
`.values` loop it makes the implicit topic read-only, as a literal list's is.
Assigning to it dies with "Cannot assign to an immutable value", as in rakudo,
`.VAR` reports the value's own type, and an `<->` parameter refuses to bind.
A container held as a Map value (an Array) is still mutable through the topic,
and an ordinary Hash's `.values` still alias.

The same shape through `.map` (`%map.values.map({ $_ = 3 })`) does not write
the Map but still accepts the assignment; that is #19839.
