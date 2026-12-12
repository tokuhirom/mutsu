# A grammar body's `my token` is a lexical, not a method

A `my token`, `my rule` or `my regex` declared in a grammar, class or role body
used to be registered as a method of the package. It showed up in
`.^methods(:local)`, answered `<G::name>`, and — the US-ASCII breakage — it
shadowed a rule of the same name that the grammar inherits or composes, so
`grammar GC is GA { my token BIT { <.GC::BIT> } }` made `<GC::BIT>` call
itself and match nothing.

Such a declaration is now the body's lexical rule, as in rakudo: it is
registered under a key no method lookup produces, and only the unqualified
subrule resolution (`<name>` / `<.name>` in the package's rules) consults it,
ahead of the package's own rules of that name. `.^methods`, `.^can`,
`G.name` and `<G::name>` no longer see it, so `<GC::BIT>` reaches the composed
`BIT` again (#21416).
