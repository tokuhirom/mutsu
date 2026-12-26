# A block parameter may share its name with the caller's variable at no cost

`$f($n)` where `$f` is `-> $n { ... }` and the caller's `$n` is captured by a
closure took the slow general call. It now takes the light one.
