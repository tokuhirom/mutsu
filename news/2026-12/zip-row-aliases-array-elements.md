# `Z` and `zip` rows alias the Array elements

A plain `Z` or `zip(...)` row now holds the element containers of its Array
operands, as Rakudo's does. So `for @a Z @b -> ($x is rw, $y) { $x = 0 }`,
`for flat @a Z @b <-> $x, $y { ... }` and `for @a Z @b -> $p { $p[0] = 7 }`
write through to `@a`. Before, the rows were copies, and the writes were lost
or died as read-only. A List or Range operand still hands out plain values
(#21208).
