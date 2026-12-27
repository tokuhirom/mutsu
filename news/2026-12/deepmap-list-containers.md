# Writes through deepmap on a List or Seq reach the original elements

When a `.deepmap` block returns its argument, a List or Seq keeps the
element's container. For example, `.++ for @a.map({ $_ }).deepmap({ $_ })`
now increments each element of `@a`. Mapping an Array directly still creates
an Array with its own slots (#23183).
