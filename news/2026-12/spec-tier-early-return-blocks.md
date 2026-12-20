# Compiled method bodies cover early returns, blocks and zero-argument calls

The specializing tier (ADR-22739) declined any method body with a `return`
before its last statement, a bare block, a call with no arguments to an
accessor or method that is not a plain attribute read, or a truth test of a
Hash. Such bodies ran on a full frame for every call.

These shapes now compile:

- `return` inside a branch; the ops after it, which no jump reaches, are
  skipped. An op the tier cannot compile at the top level hands the rest of
  the body to the frame instead of declining the whole method.
- A bare block whose body declares no routine, no `state` variable and no
  `when`/`default`: its scope adds nothing the compiled body has to keep.
- `Type.new` with no arguments, `~~ SomeClass` for a plain user class, and
  `.elems` and truth of a built-in Hash or of an Array with no lazy tail
  (not when a role is mixed into it, the built-in is wrapped, or a user
  method overrides it).
- A zero-argument call such as `self.size` that is not a plain attribute read
  goes through the same planned method call as a call with arguments.

The Trie fixture's `merge` method now compiles, and calls `setChildren`
from the compiled body, but still hands most of its work to the frame (the
`for` loop over `.keys`), so
the fixtures' instruction counts did not move yet. Test:
`t/oo/method/method-spec-tier-early-return.t`.
