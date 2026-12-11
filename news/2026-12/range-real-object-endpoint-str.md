# The Str of a Range with a Real-object endpoint is its elements

A Range whose endpoint is a user object doing `Real` (`0..$obj`) already
iterated, reduced and indexed through the object's `.Bridge` (#20783, #20925),
but every string context still rendered the range itself: `.Str`, prefix `~`,
interpolation, infix `~` and the string comparators, `put`/`print` and the
`join` sub all printed `0..EC<19>` where rakudo prints `0 1 2`.

They now share one expansion, `object_endpoint_range_for_str`, which reads
such a range as its element list before stringifying, and `join` hands an
element that is a user `Real` object to `Real.Str` (#20942).
