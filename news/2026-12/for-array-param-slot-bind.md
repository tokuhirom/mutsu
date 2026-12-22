# Faster `for @p.kv -> $i, @a` and scalar stores

A loop with an array parameter beside another one (`for @p.kv -> $i, @a`,
`for @rows -> @a, @b`) binds its parameters straight into their variables when
the body only reads the array. Before, each iteration ran two `.elems` calls,
two element reads and two declarations.

Stores into an `is copy` parameter, into an untyped attribute of a class that
has a `:D` attribute, and `my @x = <one value>` no longer take the general
assignment path (#21074).
