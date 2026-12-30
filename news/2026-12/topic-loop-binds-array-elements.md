# `for @list { ... $_ ... }` is faster

A loop over an array with an implicit `$_` made about twice as many
instructions an iteration as the same loop with `-> $x`. For each element the
loop decided again what kind of item it was, whether `$_` may write to it and
what had to be copied back, and it kept a second copy of `$_`.

For an ordinary element of an ordinary array, `$_` is now bound to the element
in one step. Type objects, `Proxy` elements, native arrays and the like still
take the general path. What a program sees does not change: `$_` is the
element's container, so `$_++ for @list` changes the array.

`for @r { $s += $o.a($_) }`: 0.53 to 0.42 microseconds an iteration, 25% fewer
instructions. No memory is added per loop or per element.
