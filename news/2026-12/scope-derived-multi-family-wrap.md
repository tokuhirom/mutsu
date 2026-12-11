# A scope's own multi candidates get a family of their own for `.wrap`

A block or routine that declares `multi` candidates under a family visible from
an outer scope now has a family of its own, as rakudo derives a proto for such a
scope: a `.wrap` of `&name` inside the scope stays inside it, and a wrap of the
outer family no longer reaches calls made inside the scope (#20983).

A family's wrap chain hangs off its anchor candidate (ADR-20889 W1). The anchor
was the family's first-declared candidate, which for a scope adding candidates
is an outer one, so both scopes shared one chain. It is now the declaration
registered last, counting each declaration by its first registration: a scope
registers its candidates when it is entered, after every scope around it, so
that declaration belongs to the innermost scope that declares candidates of the
family. A scope that declares none still shares the outer family.

While testing this, a tie between a nested scope's candidate and an outer
candidate of the same signature turned out to be reported as ambiguous, where
rakudo picks the inner one; that is #21049.
