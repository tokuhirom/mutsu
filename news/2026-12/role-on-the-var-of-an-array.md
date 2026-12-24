# A role mixed into `@a.VAR` is the array's own

`@a.VAR does R`, also from a `trait_mod:<is>(Variable $v)`, now mixes the role
into the array or hash itself, as in Rakudo, where that container is the
aggregate. Before, the variable turned into a wrapper that had lost its
elements, and reading the role in a sub after an assignment overflowed the
stack.

The `where` of a capture parameter reads the capture under its name, also in a
sub of that name: `sub c(|c where { c.elems == 2 })` called itself without end.
