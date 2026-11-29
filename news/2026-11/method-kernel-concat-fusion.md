# A method kernel joins a `~` chain once

A leaf method kernel (ADR-19537 D3) used to run `$.name ~ " has " ~ $.legs ~ " legs"`
as three separate `~` operations, each building an intermediate `Str`. The kernel
compiler now fuses a left-associated `~` chain into one `ConcatN` op (up to eight
pieces). It joins every piece once, through the same
`str_prim::Joiner::join_plain_pieces` routine that string interpolation uses. A
`Num` piece falls back to folding through `str_prim::concat`, the `~` operator's
own routine.

Fusing cannot change the order of any observable effect. Every piece on a
kernel's stack is already a plain `Str`, `Int` or `Num`, and anything else bails
the whole kernel to the slot frame before any join runs. NFC is renormalized
once over the joined text, which gives the same result as renormalizing at each
seam.

`join_plain_pieces` is now generic over its piece type, so the VM stack and the
kernel stack share one implementation. When the first piece is a flat `Str` that
nothing else holds, it also appends to that buffer in place, as `~` does with a
unique left operand. `self.describe() ~ " (" ~ $.breed ~ ")"` therefore reuses
the callee's freshly built string instead of copying it.

bench-class with the JIT went from 198.5M to 192.2M instructions under
`BENCH_DET` (-3.2%), with the same allocation count as before.
