# An `our token` is a member of its grammar's stash

`our token t { ... }` in a grammar registered the rule, and `&G::t` resolved it,
but the grammar's stash had no `&t` entry: `G::<&t>` was `Any` and `G::.keys`
did not list it. An `our token`/`our rule` is now recorded by its qualified name
and served by both the keyed stash lookup and the whole-stash build, with the
same Regex `&G::t` gives.

Stache's `t/grammar.t` (`.text ~~ Stache::Base::Grammar::{'&text'}`) now
passes, so with #20804 every Stache test file matches rakudo (#20805).
