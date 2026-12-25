# `($b = 1 X 2, 3)` assigns `1`

An assignment to a `$` variable in the middle of an expression is tighter than
`X`, `Z`, `...` and `minmax`, so `($b = 1 X 2, 3)` stores `1` in `$b`. It used to
store the whole list. `my @r = $b = 1 X 2, 3` follows the same rule.

Braces that declare a variable are a block even if they look like a hash, so
`(^3).map({ $++ => $-- })` works.
