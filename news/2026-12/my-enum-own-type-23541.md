# A `my enum` no longer replaces another enum of its name

`enum E <a b>; { my enum E <c d> }; E.enums` answered the block's values after
the block: an enum was stored under its name alone. A `my enum` whose name
another type holds already is now a type of its own declaration, as a
`my class` is. The outer enum, a core one (`Signal`, `Order`) and a sibling
block's `my enum` keep their values, their coercion and their type checks, and
the name goes back to the outer type when the block, branch, loop or routine
ends.

A routine's `--> T` now names the type its own scope sees, not a type of that
spelling the calling block declares. This holds for a `my subset` too.
