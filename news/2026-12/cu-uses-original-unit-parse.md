The main program now retains its original, spelling-aware parser tree before
frontend lowering when it contains no `use` or parse-time `BEGIN` and has no
`-M` preloads. A conservative ASCII keyword check avoids changing the
executable parse of excluded programs; a typed AST visitor confirms the
eligibility after parsing. `$*CU` and
CHECK-time resolution refresh convert that tree without parsing the source or
replaying slang answers. A CHECK phaser can inspect and rewrite it. Units with
imports, parse-time `BEGIN`, or `-M` preloads, modules, EVAL, and cache hits continue to use the
source conversion path until they can retain an equivalent syntax tree.
A pending `$*CU` obtained by a parse-time `BEGIN` is still filled in place.
