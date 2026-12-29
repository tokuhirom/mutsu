# Methods with a `$x is raw` parameter are called faster

`method m($x is raw)` now runs in the same light frame as a method with a plain
parameter, once the argument's container has been found.
