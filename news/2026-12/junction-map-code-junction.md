# `Junction.map` with a junction of Callables autothreads

`(1|2).map(any(*+1, *+2))` died with `Cannot map a Junction using ...`
(#20716). A junction of Callables does not bind `map`'s `&code`, so rakudo
autothreads the whole call: over the receiver's values, then over the
Callables, giving `any(any((2), (3)), any((3), (4)))`. The `Junction.map` row
now does the same, keeping each junction's kind; a plain Callable still maps
the junction as one item. A non-junction receiver given a junction of
Callables is a separate gap (#21223).
