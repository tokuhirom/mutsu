# A TRIR routine can build a capture-free WhateverCode

ADR-20992 amendment B.6 lands. A routine whose only inner code is
WhateverCode literals that name no free lexical (`*.key`) used to be skipped
by the TRIR gate outright, because any closure set `has_inner_subs`. It is now
offered to the TRIR compiler, which builds each such literal with a new
`TrOp::MakeClosure`: the VM's own `MakeLambda`, run over a self-contained
template (the closure's `SubDecl` and compiled body) that the routine's
bytecode compile recorded for that very AST node. The template holds no
reference back into the bytecode chunk, so it is encoded into the precomp
cache whole (cache format 87).

Whether a literal is capture-free is decided twice, and both must agree: an
`ast_visit::Visit` pass over its body (only `*`, literals and statically
named method calls) and the compiled body's capture metadata (no free
variable, lexical sub, `OUTER::`, nested closure, `state`, shared `$/` or
topic).

With the zen slice (`$x<>`), `=:=` between two bare values and `.sort` also
admitted, JSON::Fast's `pretty-associative` and `unpretty-associative` now
run in TRIR, so the per-hash-value `jsonify` calls no longer enter TRIR from
the bytecode loop. Callgrind, release build, encode slope over N=20..80:
2.996M to 2.897M instructions per encode (-3.3%).
