# `OUR::key` finds an enum's key, and `M::x` no longer finds `our $x`

The keys of an `our` enum are found through `OUR::`, `GLOBAL::`, `MY::`, `UNIT::`
and `LEXICAL::`, in the `OUR::key`, `OUR::<key>` and `OUR::('key')` spellings
(#24142). `M::x` and `M::('x')` no longer answer with the package's scalar
`$M::x`: they find its routine, type or enum key of that name, or nothing.
