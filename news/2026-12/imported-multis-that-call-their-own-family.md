# Imported multis that call their own family are faster

A `multi` imported from a module took the general call path when its body calls
another candidate of the same family. It now runs on the light one. The test of
`Concurrent::PriorityQueue` that pushes and shifts numbers takes 6.5 s instead of
8.8 s (Rakudo: 2.5 s).

`samewith` in a method that is no `multi` refuses a store through an attribute or
a dynamic variable handed on to a `\x`, instead of losing it.
