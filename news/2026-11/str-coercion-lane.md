# `.Str` on a plain Str or Int skips the dispatch chain

JSON::Fast's encoder calls `.key.Str` on every pair it writes (`str-escape(.key.Str)`)
and `.Str` on every integer. Each one walked the method dispatch chain's
receiver probes before the chain's tail asked the native method table: ~7k
instructions per `.Str` at a `CallMethod` site, for what is the receiver itself
on a `Str`.

A lane at both `CallMethod` and `CallMethodMut` sites now runs that tail
directly. It is gated like the Pair accessor lane: `.Str` with no arguments or
modifier, on a plain `Str` or `Int`, with nothing that replaces the built-in
row (no shadowing declaration, augment, wrap chain or user `^find_method`, and
no binding shared between threads). A pending accessor-ref request, which
`str-escape`'s sigilless parameter puts on its argument, matters only to an
instance's accessor, so the lane consumes it as the chain does.

On `bench-json-fast-encode` (release builds) this is 493.5M → 484.8M
instructions on the JIT row (−1.8%).
