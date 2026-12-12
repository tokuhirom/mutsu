# `subbuf-rw` refuses a WhateverCode start

`$buf.subbuf-rw(*-1)` used to resolve the `WhateverCode` like `subbuf`'s
`&From` candidate and hand back the last byte. Rakudo's `subbuf-rw` has no
such candidate: it coerces `$from` (with `.Numeric` in the method, `.Int` in
the routine) and dies with `X::Multi::NoMatch`. mutsu now does the same, for
the read form and for an assignment through either spelling. A `Callable`
element count (`$buf.subbuf-rw(1, *-1)`) is still an end index. (#20726)
