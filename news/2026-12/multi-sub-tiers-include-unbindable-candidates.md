# Multi-sub tiers count the candidates a call cannot bind

Rakudo sorts every candidate of a multi into tiers by narrowness, and it does
this once for all calls. A call is ambiguous only when two candidates that
both accept it share a tier. mutsu built the same topological tiers. For a
multi *sub*, though, it left out every candidate that the current arguments
could not bind. Multi methods already compared such candidates by their
declared types.

Here is the case that broke. Take `multi t(Ident)`, `multi t(Term)` and
`multi t(Term::My)`, and call `t` with a `Term::Ident is Ident does Term`. The
unbindable `Term::My` candidate puts `Term` into a later tier, so rakudo picks
`Ident`. mutsu ignored that candidate, found `Ident` and `Term` tied, and
raised `X::Multi::Ambiguous`. Alma's linter dispatches its `traverse` multis
over its Q types in exactly this way. Unbindable sub candidates now take part
in the tier relation by declared type, as method candidates already did.
