# EVAL reads its caller's type names instead of copying them

Every string `EVAL` collected the registry's ~490 type names and every enum value into fresh
vectors, then inserted them one by one into the parser's root scope, the RakuAST frontend's
`NameScope` and the core type fold: about 1.5M instructions per call that grew with the
program, not with the snippet. The registry-derived names are now built once per change of the
registry's type keys and shared: the parser's root scope and `NameScope` look names up in them,
and the fold checks only its ~80 foldable names against them (ADR-22586 D2/D3). The arithmetic
`EVAL` of #22586 went from 2.12M to 0.63M instructions per call (3.53M before ADR-22586).
