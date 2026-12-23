# A `$` parameter of a small routine holds a List as one item

`sub f($l) { g($l) }` passed the elements of a List argument to a `*@a` of `g`, and `sub h($l) { $l }` returned the bare List. A routine that runs on the typed tier now binds a `$` parameter as every other routine does: `f((1, 2))` hands `g` one item, and `h((1, 2)).raku` is `$(1, 2)` (#23186).
