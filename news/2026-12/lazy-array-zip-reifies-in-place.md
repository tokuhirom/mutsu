# A finite zip reifies a lazy array as rakudo's does

A `Z` or `zip()` that is bounded by a finite column reads a lazy-tailed
`Array`'s elements through its lazy view. The view is a copy, so the array
itself stayed unreified, and `my @a = lazy 1, 2, 3; my @z = @a Z 4, 5, 6;
@a.elems` died with "Cannot .elems a lazy list" where rakudo answers 3.

Rakudo pulls the elements through the Array's own iterator, which reifies
them in place. An Array whose every element was read turns eager; one with
elements left stays lazy. mutsu now reifies each zipped array through the
rows the zip produced, plus one element, which tells whether its source ended
there. `X`, `roundrobin()` and a zip of only lazy columns leave the array
lazy, as rakudo does (#20152).
