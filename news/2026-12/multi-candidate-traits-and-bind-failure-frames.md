# A trait on a multi candidate stays with that candidate

`multi sub nlen(Str --> size_t) is native {*}` beside `multi sub nlen(Int $n)` took the `Int` calls too: a role that a trait composes onto one candidate was bound to the name.
Dispatch now picks the candidate first, and a `CALL-ME` the role provides runs for that candidate only (#23839).

A call whose arguments do not bind names the routine it called in its backtrace every time, not only on the first call of a site, and for a wrong number of arguments too (#23843).
