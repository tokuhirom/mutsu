# Raw parameters do not write native variables, and nested list assignments check types

A `$x is raw` or `\x` parameter given a native variable or attribute (`int`,
`int8`, `num32`, `str`, ...) binds its value, as in Rakudo: a store to the
parameter dies and the variable keeps its value. An `is rw` parameter still
writes the variable.

`($k, $l) = "x", 6` in a sub nested in the routine that declares `my Int $k`
dies with a type error. It stored the string. So does any assignment that is a
part of an expression there.
