# A scope's own multi candidates get a family of their own for `.wrap`

A block or routine that declares `multi` candidates under a family visible from
an outer scope now has a family of its own, as rakudo derives a proto for such a
scope: a `.wrap` of `&name` inside the scope stays inside it, and a wrap of the
outer family no longer reaches calls made inside the scope (#20983).

A family's wrap chain hangs off its anchor candidate (ADR-20889 W1). The anchor
was the family's first-declared candidate, which for a scope adding candidates
is an outer one, so both scopes shared one chain. The parse now stamps each
`multi` candidate of a nested scope with how deep that scope is nested
(`FunctionDef::scope_depth`, carried as the internal `__scope_depth` trait),
and the anchor is the first-declared candidate of the deepest declaring scope.
A scope that declares none still shares the outer family. Candidates the parse
stamps nothing on (an `EVAL`'s, a module's) count as top-level ones, as before.

While testing this, a tie between a nested scope's candidate and an outer
candidate of the same signature turned out to be reported as ambiguous, where
rakudo picks the inner one; that is #21049.
