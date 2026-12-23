# Unpacked parameters are read-only, and `<->` writes through them

`for @a -> ($x, $y) { $x = 9 }`, `given @p -> ($x, $y) { $x++ }`, `if $v -> $x { $x = 9 }` and `while $v -> $x { $x++ }` are refused as in rakudo, unless the parameter is `is rw` or `is copy`. `for @a <-> ($x, $y) { $x = 9 }` writes the elements of `@a`; it had changed a copy.
