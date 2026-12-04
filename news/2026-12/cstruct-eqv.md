# Two CStruct objects with equal fields are `eqv`

Rakudo calls two defined objects `eqv` when they have the same type and the
same `.raku`. mutsu compared a user instance's attribute map instead. A
Raku-built `is repr('CStruct')` object keeps its fields in native memory. The
map holds hidden bookkeeping: the body's address and the block that owns it.
No two objects share these, so two structs with equal fields were never
`eqv`, and `is-deeply` on them failed (#20185).

`eqv` on a CStruct now compares what its default `.raku` renders. That
rendering reads each field from C, as the exception classes already did.
Math::SparseMatrix::Native's `t/02-access.rakutest` passes in full.
