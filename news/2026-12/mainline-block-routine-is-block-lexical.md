# A mainline block's own routine no longer leaks into unit-level routines

A routine declared in a block of the unit's mainline (`{ my sub h { ... } }`,
a bare `sub h` in an `if`/`for`/`while`/`given` body) was registered under
the unit's `GLOBAL::h` while the block ran. A routine declared at the unit's
top level that called its own `h()` then reached the block's `h` whenever it
was called from inside the block (#20766). Rakudo resolves `h` lexically, so
the unit-level routine always sees the unit's `h`.

This is the routine half of ADR-20766, §2 step 3. When the block's own
routine is closed (it reads no variable of the block, holds no `state` or
`once`, is not a `multi`, and the block takes no `&h` of it or `EVAL`s), the
compiler now makes it a frame lexical of the block, as ADR-0113 does for a
`my sub` in a routine body: it registers nothing, and the block's calls,
including those from closures and routines declared in the block, reach it
through the chunk's lexical routine table. Each block gets its own constant
for the name, so the call sites of two blocks that declare the same `h` and
of the unit's `h` stay apart.

Routines that do not qualify keep today's behaviour until the block tier of
§2 steps 2 and 4 lands. The same work fixed a frame-lexical routine whose
`exit` was trapped by a dynamic `&*EXIT` hook: the leave it raises now ends
the routine on the zero-argument fast call path too, instead of unwinding
the whole program silently.
