# A short list initializes a typed shaped array

`my Int @c[3] = 1, 2` died with "Type check failed for an element of @c;
expected Int but got Any". The shaped constructor seeds the cells the list does
not reach with the `Any` marker, and the typed coercion re-seeded that marker
with the element type object only when the declaration had no initializer at
all. It now does so for every cell that is still a hole, so the array reads
`[1, 2, Int]` as on rakudo. A written `Any` element is assigned, not a hole, and
still fails the type check.

Colorizable's `!split-colors` (`my Int @colors[3] = ...split(';', :skip-empty)».Int`)
no longer dies on a plain string (#20966).
