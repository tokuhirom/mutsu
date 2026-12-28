# Accessors at the end of a block answer directly

The last value of a block, and each value in a list it answers, is asked for as
a container: `$_ = 1 for @o.map({ .x })` writes the attributes when `x` is
`is rw`. An accessor that is not `is rw` has only its value to give, and now
gives it from the attribute's slot instead of taking the whole method call:
`@o.map({ (.x, .y) })`, `{ .x => .y }`, `{ .value, .key }`.

`sort`, `min` and `max` read the key of `{ .x }` or `*.x` the same way.
