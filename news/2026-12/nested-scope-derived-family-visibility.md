# A nested scope's multi family no longer sees later outer candidates

rakudo derives a proto for a scope that declares `multi` candidates when it
compiles the scope's first candidate, copying the outer candidates known at
that point. An outer candidate declared textually after that point is not in
the scope's family, although it is hoisted:

```raku
multi r(Int $x) { "r-int" }
{
    multi r(Num $x) { "r-num" }
    say r(True);    # r-int (mutsu said r-bool)
}
multi r(Bool $x) { "r-bool" }
```

mutsu keeps one flat family per name, so the block's call saw the later
`r(Bool)`, and a later outer candidate with the signature of one of the
block's made the call ambiguous.

The parse now stamps a nested scope's candidate with where it reached it, on
the same scale as the program's top-level candidates (`__scope_order`,
`FunctionDef::parse_order`). Every candidate gather (the bare-name dispatch
plan, the `callsame` chain, a qualified call, `&r`) drops the outer candidates
stamped after the innermost declaring scope's first candidate
(`wrap_tables::retain_derived_family`). Candidates with no parse stamp (an
`EVAL`'s, a module's) are kept as before. Closes #21049.
