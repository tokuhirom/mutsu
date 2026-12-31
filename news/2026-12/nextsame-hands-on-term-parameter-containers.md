# `nextsame` past a `\h` parameter writes to the caller's variable

A `multi` candidate reached by `nextsame` or `callsame` from one with a `\h`
parameter now writes to the variable the call was given. It used to look the
variable up by name, and could change an outer variable of the same name.

`$v[0] = 7` for a `$v` that holds a `Pair` or a `Version` replaces the value, as
in Rakudo, also through a `\h` or a captured variable. It used to wrap the new
value in an array.

A store into an item no longer replaces a `Pair` that a variable holds: through a
`\h` or a closure, `h<a> = 9` made a new hash of it. `h[*-1] = v` and
`h<a b> = 1, 2` reach the array or hash that such a variable holds; the slice
used to be lost.
