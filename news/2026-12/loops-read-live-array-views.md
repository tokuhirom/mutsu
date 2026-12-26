# A loop over a view of an Array reads the live Array

`for @a.values`, `.kv`, `.pairs`, `.antipairs`, `.flat`, `.batch` and `.rotor`
now go on with the elements that the loop body pushes to `@a`, as `for @a`
does (#23277). The topic of `for @a.kv { ... }` is the container of the element,
so `$_ = 5` writes it. Before, that write died, and a push in such a loop could
put indexes into the Array.

`$x.list` of a number or a string holds the container of `$x`, so
`$x.list.map({ $_++ })` and `for $x.list { $_ = 7 }` write `$x` (#23413).
