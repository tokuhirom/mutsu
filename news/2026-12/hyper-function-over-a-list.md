# `@p >>[&f]<< @q` works again when `@p` is a List

A hyper operator that calls a function stores the left side back only when the function changed it.
The unconditional store was refused for a List bound to an `@` parameter. `splice` into a native
array also reads an inserted element that something holds a reference to.

(#23569)
