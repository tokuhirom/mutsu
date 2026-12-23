# A `*%o` slurpy holds the caller's own values and containers

`for %o<l>` in a `sub f(*%o)` called as `f(l => [1, 2])` or `f(:@l)` now loops over the elements; it ran once over the whole array ([#23284](https://github.com/tokuhirom/mutsu/issues/23284)). `f(|%h)` passes the elements of `%h` themselves, so `%o<x> = 7`, a named `is rw` parameter and a loop over `%o.values` write to `%h` ([#23285](https://github.com/tokuhirom/mutsu/issues/23285)).
