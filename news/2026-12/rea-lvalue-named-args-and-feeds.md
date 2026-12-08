# Named arguments on lvalue calls, and feeds into `f()` that run twice

Two wrong answers found by the REA-only ecosystem sweep (ADR-20342):

- `$session.state('step', :default(0)) = 1` (Auth::SASL) died with "Too many
  positionals": the parser rewrites an assignment to a call into a helper
  call whose argument list is a list literal, and a colonpair inside that
  list became a positional Pair. The list now mints named-argument pairs
  (ADR-0021) for its fat-arrow / colonpair elements, for method and sub
  lvalue calls and their `++`/`--` forms alike.
- `sub g { $n ==> f() }` worked once and failed the second time it ran
  (CUID). The feed appended its source after the parser's internal call-site
  marker argument, which the call machinery expects to come last; the fed
  value now goes before it. The static "will never work with declared
  signature" check also no longer refutes the written arity of a feed's sink
  call, which receives the source as one more argument.
