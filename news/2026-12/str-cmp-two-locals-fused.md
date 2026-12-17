# `$a eq $b` / `$a lt $b` on two locals compares in place

A string comparison of two plain lexicals (`eq`, `ne`, `lt`, `gt`, `le`,
`ge`) now compiles to one fused op that compares the two slots' `Str`s where
they live, instead of cloning both onto the stack, and a loop the JIT compiled
runs it through a shim of its own. The order comparisons (`lt`, `gt`, `le`,
`ge`) also gained JIT shims, so a loop that uses them no longer falls back to
the interpreter. A slot that does not hold a plain `Str`, or a user candidate
of the operator in scope, runs the unfused ops as before (ADR-18357 D1).

Raku++'s `streq` kernel (`$a eq $b` and `$a lt $b` in a million-iteration
loop): 174 ms to 77 ms.
