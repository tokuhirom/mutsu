# A variable in parentheses is passed as the variable

`f(($v))` and `f($v)` are the same call, but a term in parentheses, and a term
that an `EVAL` read from the code around it, reached the parameter as a plain
value. A `\x` or `is rw` parameter could then not write to it. The parentheses
no longer make a difference.
