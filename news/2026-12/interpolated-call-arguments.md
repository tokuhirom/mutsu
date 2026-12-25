# Calls inside strings take full argument lists

`"$f([1, 2])"` passed only `2`: the arguments of a call in a string were split
at every comma, a `)` inside quotes ended the list, and an argument that did
not parse was dropped. `"$f(...)"`, `"&f(...)"`, `"$.m(...)"` and
`"$x.m(...)"` now read the argument list a call outside a string takes, and an
argument list or `[` subscript that is not closed is a compile error.
