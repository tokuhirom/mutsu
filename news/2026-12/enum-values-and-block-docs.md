# Enum values are computed at compile time, blocks take declarator docs

The value list of an `enum` runs while the unit compiles, as in rakudo:
`enum E (a => die "q")` is a compile-time error, and a variable without a value
there is refused instead of giving `(Any)`. `enum E <<a "b c">>` has two values
(it had three), and `enum E «:a(3) b "c d"»` counts on from 3.

`#|` and `#=` document bare blocks, pointy blocks and the blocks of `if`, `for`
and the like. A `#=` inside or behind the condition of a `subset` documents the
subset. The "Missing declarand" warning shows the source line.
`.^submethod_table` answers the submethods themselves.

Errors that changed: a class that inherits from a subset, package or module
("S does not support inheritance, so A cannot inherit from it"), a second
`where` of a subset, a missing metamethod of a subset, a constant declared
twice (shown at the second one), and an undeclared variable next to code that
runs at `BEGIN` time.
