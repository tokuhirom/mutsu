# `samewith` hands on its variables

A variable given to `samewith` now reaches the next activation as a container:
`multi p(\h) { samewith(h, 5) }` with `multi p(\h, $z) { h = h + $z }` stores
into the caller's variable instead of dying. The same holds for methods that
are no `multi` (`samewith(self, $x)`) and their `is rw` parameters.

`samewith` in a sub named like a core routine (`sub copy`, `sub flat`) calls
the sub again and no longer the core routine.
