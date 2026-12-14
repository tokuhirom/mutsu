# Rebinding the iterated array inside a `for` no longer redirects the loop

`for @b -> $x { ... }` aliases each element back into `@b` so that `$x is rw`
and `$_` writes land in the array. The alias looked `@b` up by name on every
iteration, so a `@b := [...]` inside the body made the remaining iterations
read (and write) the new array instead of the one the loop started over
(#22125). Rakudo keeps iterating the original array.

The alias plan now captures the array value at loop entry and uses it for
every iteration. Element stores into the original array are still seen.

Assigning a whole new list to the same array (`@b = ...`) inside the body
still changes the remaining iterations, because array assignment replaces the
contents of the same storage in place; that part of #22125 stays open.
