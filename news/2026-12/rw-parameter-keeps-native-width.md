# An `is rw` parameter keeps the width of the caller's native variable

An `int8`, `uint16` or `num32` variable passed to an `int $x is rw` or
`num $x is rw` parameter took values it cannot hold: `sub f(int $x is rw) { $x = 400 }`
left 400 in a `my int8 $i`. The store now wraps to the variable's own type, so
`$i` is -112, as in Rakudo.
