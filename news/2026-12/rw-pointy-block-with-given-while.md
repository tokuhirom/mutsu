# `<->` on `with`, `given` and `while` makes the parameter `is rw`

The read-write pointy block `<->` made its parameter `is rw` only on `if`. On
`with` the parameter stayed read-only (`with $x <-> $y { $y = 7 }` died with
"Cannot assign to a readonly variable"), `given` did not accept `<->` at all,
and `while` copied the condition, so even `while $i -> $j is rw` did not write
`$i` back. All four now share one rule (`rw_block_param`), and a `while`
parameter that is `is rw` binds the condition's container. An
`else -> $y is rw` binds the condition's container too, the way the
then-branch's parameter does (#20643).

`for ... Z ... <->` still does not write through, because a zipped row copies
the values. That is #21208.
