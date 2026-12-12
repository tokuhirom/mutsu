# RakuAST evaluation in the local gate

`scripts/dev gate` now runs focused tests that are listed in the RakuAST evaluation ratchet through
`EVAL(slurp($file).AST)` on the debug build. The full gate runs the complete ratchet with the release
build using the same command as CI. Both profiles report failing test files in the gate verdict.
