# `for f()` throws when `f` fails

A `for` loop whose source is a plain `Failure` (`for f()`, `for +"x"`,
`for @a[*-5]`) now throws the exception, as rakudo does, instead of running its
body once with the `Failure`. A variable or an element that holds a `Failure`
is still one item, and `.item` and `$(...)` answer the `Failure` itself.

Storing to a symbolic name that no variable of the named scope has
(`$::('MY::x') = 5`) throws `X::NoSuchSymbol`. `DYNAMIC::{$key}++`, and passing
or binding `DYNAMIC::<$*x>`, reach the dynamic variable's container (#23496).
