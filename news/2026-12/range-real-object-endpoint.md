# A Range with a Real-doing object endpoint iterates

A Range whose endpoint is a user object doing `Real` (numeric through its
`.Bridge`) used to iterate as if the object were 0: `^$obj` was the empty `^0`,
and `(0..^$obj).list` returned the unexpanded range. The VM now reads such an
endpoint's `.Bridge` when a `for` loop or a list method walks the range. The
object stays the endpoint, as in rakudo: the range's first element is the start
object itself, its successors are `.Bridge + 1`, and `.min`/`.max` return the
object. Binary::Structured's `t/040-array.t` now passes (#20783). List
assignment, reduction, indexing, `ACCEPTS` and `.raku` of such a range are
#20925.
