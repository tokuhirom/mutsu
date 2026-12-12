# `CALLER::LEXICAL::` inside a `for` body sees the scope running the loop

A `for` body -- a block or a statement modifier -- is a Raku block whose caller
is the scope that runs the loop, so `CALLER::LEXICAL::<&a>` written in it is
that scope's `&a`. mutsu compiles the body inline in the routine's own frame,
so the frame-level `CALLER` skipped that scope and looked in the routine's
caller instead: `CALLER::LEXICAL::<&a>.wrap(...) for 1` wrapped nothing and a
block-scoped sub kept running unwrapped (#21524).

The compiler now rewrites each `CALLER::` that only steps out of an inlined
`for` body (the levels `callframe_block_depth` already counts for `callframe`)
into a step within the frame: `CALLER::LEXICAL::` there is the frame's
`LEXICAL::`, and `CALLER::CALLER::LEXICAL::` inside one body is the routine's
caller. Only the `LEXICAL` forms are rewritten; `CALLER::<$x>` still reaches
dynamic variables only.
