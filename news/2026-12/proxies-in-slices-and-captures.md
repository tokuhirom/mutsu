# An element bound to a `Proxy` is stored through it by slices and by `|c`

`@a[0, 1] = 5, 6`, `%h<a b> = 5, 6`, `@a[0;1] = 5` and `%h{'a';'b'} = 5` over an
element that is bound to a `Proxy` run its STORE. They replaced the `Proxy` by
the value, without an error.

A `|c` parameter of a sub holds the `Proxy` it was given, as that of a method
did: `c[0] = 9` and `inner(|c)` with an `is rw` parameter reach it. `$c[0] = 9`
on `\($p)` was lost. `.raku` and `eqv` of a Capture read what the `Proxy` holds.

`$c[0;1] = 5` on a Capture stores in the argument `$c[0]`; it was lost as well.
