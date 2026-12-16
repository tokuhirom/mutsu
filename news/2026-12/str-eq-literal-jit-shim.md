# `$ch eq ' '` in a JIT-compiled loop skips the interpreter dispatch

A fused `$local eq 'literal'` (or `ne`) inside a loop the JIT compiled went
through the generic step shim, which re-enters the interpreter's dispatch for
one length test and `memcmp`. It now has a shim of its own that runs the
op's plain-`Str` arm directly and hands every other case (a non-`Str` slot,
a user `infix:<eq>` in scope) to the generic op (ADR-18357 D1).

Each `|| $ch eq ' '` in a tokenizer-style predicate costs 231 Ir instead of
369 (callgrind, profiling build, warm).
