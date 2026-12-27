# `BEGIN` in a block or sub reads a constant of the program again

`constant c = 1; { say BEGIN c }` failed with "Variable '$c' is not declared". Since the check that tells `$c` from a constant `c`, the bindings that a `BEGIN` run at parse time leaves for the program looked like a use of `$c`. A constant's own declaration already holds its value, so no binding is left for it.
