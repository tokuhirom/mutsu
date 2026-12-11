# Nil through an `is rw` accessor resets the element to its default

A real Array or Hash element is a Scalar container, which cannot hold `Nil`:
storing one restores the container's default (`is default(...)`, else the
element type object, else `Any`; ADR-0049). A direct `%h<k> = Nil` did that,
but a store through a user `is rw` accessor that hands back the element
(`multi method AT-KEY($k) is rw { %!e{$k} }`, `method at($i) is rw { @!e[$i] }`,
an `is rw` sub) stored `Nil` itself, as did a slice element past the end of the
right-hand list (`$obj<x y> = 5`).

The container write-through now resets `Nil` there: a slot not yet promoted
to a cell takes its container's hole value (`EntryTerminal::insert`), a
promoted or `:=`-bound slot its cell's own default (`cell_nil_reset_value`),
and the indexed-attribute accessor path the container's default (#20946).
