# Writes through deepmap on a List or Seq reach the original elements

When a `.deepmap` block returns its argument, a List or Seq keeps the
element's container. For example, `.++ for @a.map({ $_ }).deepmap({ $_ })`
now increments each element of `@a`. Mapping an Array directly still creates
an Array with its own slots (#23183).

Postfix `>>++` and `>>--` now update each element before pulling the next
one from a gather or a deferred list operation. For example, starting with
`2, 2, 3`, `@a.squish>>++` leaves `3, 3, 3` because each comparison sees
the preceding write.
