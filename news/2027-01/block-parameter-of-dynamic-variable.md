# A block's parameter can write to a dynamic variable

`given $*d -> $x is rw { $x = 5 }`, and the same with `with`, `is raw` and
`\x`, change `$*d`. The write was lost.
