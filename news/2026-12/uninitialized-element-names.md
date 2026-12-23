# Warnings about uninitialized elements name them, and `.&{ … }` binds its invocant

"Use of uninitialized value" now names an element as Rakudo's container names
do: `@a[$i]` and `@a[*-1]` are `@a`, a missing `@a[$i]` is `@a[7]`, a missing
`%h{$k}` is `%h{'k'}`, and an element of an array no variable was declared as is
`element`. The topic of `.map`, `.grep`, `.first`, `given @a[0]`, `for @a[0]`
and a hyper call is named after its array too (#23062).

- `$x.&{ $_ = 5 }` assigns to `$x`. The block used to get a copy.
- `join`, `.join`, `~` and `.Str` ask a type object in a list, and every value
  of a hash, for its `Str`, and warn for an undefined one, also inside a nested
  array, hash or pair. `%h.Str` rendered such a value as `(Int)`.
- An undefined `join` separator warns.
- `+Bool` and `+E` on a type object die as in Rakudo: `X::Multi::NoMatch`, and
  `X::Constructor::BadType` for an enum.
