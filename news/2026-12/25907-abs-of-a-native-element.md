# `abs` of a native element is an `Int`

`abs(@a[0]) + $i` wrapped around at 64 bits when `@a` is a native array, and so
did `abs` of a name bound to a native variable. As in Rakudo, only `abs($i)` of
a native variable, or of native arithmetic, wraps.
