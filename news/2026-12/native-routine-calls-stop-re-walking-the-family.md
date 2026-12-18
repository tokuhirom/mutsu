# Calls of an `is native` routine stop re-walking its multi family

NativeCall binds each `is native` routine's `$!do`, which puts the routine on
the wrap probe: every by-name call asks whether the routine it reaches is
wrapped, and to answer, it resolves the name. That resolution starts by asking
whether the name has `multi` candidates in scope. The `&self` form of that
question only reads a memo the `&mut` call paths fill, and nothing filled it
for a native routine's name. So each call of the routine walked the candidate
keys and built a qualified probe for every package in scope. It did this
twice per call: once at the TRIR door and once in the general call path.

The `&mut` callers now fill the memo before they resolve. The `&self` probe
also stops building the package chain and base-name keys when the memo
already has the answer. On top of that, the probe remembers which routine a
plain bare name resolved to, under the same key the ordinary call-resolution
memo uses plus the running frame's package and unit, so a native routine's
name is resolved once rather than on every call. Whether that routine is
wrapped is still read afresh on each call. A call of any other name now
skips the probe after one check against a small filter of the names a
`$!do` rebind or a family wrap ever touched. #22667 has the numbers
for Anton's Find-clusters benchmark.
