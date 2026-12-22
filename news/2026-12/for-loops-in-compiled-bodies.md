# `for` loops over arrays run in compiled method bodies

A method that the specializing tier compiles can now run these loops in the
compiled body instead of leaving the rest of the method to the general path:
`for @a -> $x` and `for @a -> @row` over an attribute or an argument,
`for @a.kv -> $i, $x`, and `for $a .. $b -> $i` / `for $a ..^ $b -> $i` over
Ints. `next` and `last` in such a loop are compiled too (ADR-22989, #21074).
