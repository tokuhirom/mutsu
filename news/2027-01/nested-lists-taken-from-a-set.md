# `(-)` takes a nested list as one element, and complex numbers sort by value

- `(1, 2, 3) (-) (1, (2, 3))` is `Set(2 3)`: the items of the list on the right are taken as they are, as in Rakudo. mutsu flattened it. A `Bag` or `Mix` on the left, three or more operands, `X(-)` and `Z(-)` still flatten.
- `sort`, `min` and `max` ordered a `Complex` beside another number by their texts, so `(1+2i, 3).min(-*)` was `1+2i`. They use the order of `cmp` now, and `cmp` itself orders a NaN part after every other number, whichever side it is on.
- `sort(&by, [])` is an empty `Seq`, not a list.
- `$o<a> = 7` on an object that has only an `AT-POS` or an `ASSIGN-POS` is refused ("does not support associative indexing"), and `$o[1] = 7` on one with only the key methods is out of range. The store was dropped. `temp` and `let` refuse it too.
- `%h[();"n"]:!k` and `$value[();0]:delete` are `()`.
