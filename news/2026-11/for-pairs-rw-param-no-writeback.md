# `for @a.pairs -> \p` no longer overwrites `@a` with its own Pairs

A `.pairs`/`.antipairs` loop hands its parameter a `Pair` that wraps the
element. The implicit topic already knew not to write that Pair back over the
element, but a rw parameter — a sigilless `\p`, which binds raw — still went
through the rw-parameter writeback, so

```raku
my @a = 1, 2;
for @a.pairs -> \p { }
say @a;    # was [0 => 1 1 => 2], now [1 2]
```

and a nested loop over the same array saw `0 => 0 => 1` on its second pass.
The rw writeback is now suppressed for a Pair-wrapping source as well; a write
through `p.value` still reaches the element through the Pair's rw value alias.

The bug was old, but #19357 (a module's exported uppercase `@`/`%` variables
resolved without the slow scan) let the loop find a module-level source like
PDF's `BEGIN my uint8 @HexEnc` for the first time, so PDF's ASCIIHex filter
started corrupting its own encoding table and dying with `Index out of bounds`
(#19485).
