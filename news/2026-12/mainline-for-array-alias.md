# Faster top-level `for` loops over an array

A `for @a { ... }` loop at the top level of a program looked the array up
by name on every iteration, so that `$_` could alias the element. It now
remembers where the array lives when the loop starts, and reads it from
there. Each iteration of such a loop costs about 1,000 fewer instructions.
