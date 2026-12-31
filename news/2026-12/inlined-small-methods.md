# Small methods are inlined into their callers' machine code

A hot method that calls a small one (`self.add(1) + self.add(2)`, a getter, a
one-line setter `method set($x) { $!w = $x }`) now runs the small method's body
as part of its own machine code (ADR-22989, #22733). The body must only compute
a value from its arguments and attributes, or store one attribute last. Such a
call costs a few hundred instructions instead of about 1,600. The accessors that
`has $.x` generates are read from machine code too.

A redefined, wrapped or overridden method, a role mixed in, or an argument of
another type is noticed at the call, which is then made as before.

`MUTSU_SPEC_INLINE=off` turns the inlining off, and `MUTSU_VM_STATS=1` reports
the inlined calls as `inlined=` in the `spec-tier:` line.
