# A WhateverCode slice of a Blob resolves against its length

`$blob[1..*-2]`, `$blob[*-3..*-1]`, `$blob[^*]` and `$blob[1, *-1]` returned
`Nil` (or an "associative indexing" failure for the list form) where rakudo
returns the slice. The Blob/Buf subscript resolved a WhateverCode index only
when it named one position. A WhateverCode whose value is a Range or a list now
indexes the buffer again with that slice, and a WhateverCode inside a list of
indices resolves against the buffer's length, as the single-index form does.

Digest::BubbleBabble's `decode` and `validate` start with
`$fingerprint[1..*-2].rotor(6, :partial)`; its `t/01-basic.t` now passes every
assertion, as on raku.
