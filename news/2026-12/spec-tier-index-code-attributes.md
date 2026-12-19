# Specializing tier: array elements and code-attribute calls

ADR-22739 stage S3. A compiled body of the specializing tier now reads
`@a[$i]` as the frame's plain-array fast path does (an `Int` into an
untyped `List` or `Array`, with no user `postcircumfix:<[ ]>` that may
answer), binds a plain `@` parameter to the caller's untyped array as the
lean frame does, and calls a private code attribute (`&!integrand($x)`)
through the frame's call of a bound code value. A callee with a parameter
bound to the caller's variable (`is rw`, `is raw`, `\x`) is left to the
frame, which owns the variable.

With this, the region method of the numerical-integration fixture runs
compiled: `benchmarks/spec-tier/trapezoid.raku 2000` went from 3.93G to
3.49G instructions (-11.3%, `MUTSU_SPEC_TIER=off` against on). The rule's
integration loop still runs in its frame.
