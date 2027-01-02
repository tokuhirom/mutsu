# Calls that leave named arguments out are fast inside hot routines

`f($x)` for a `sub f($x, :$k)` stopped the compiled body of the routine that
calls it (`1 + f($x)`), which then went back to the interpreter. Such a call
now runs in the compiled body like one that passes `:k`.
