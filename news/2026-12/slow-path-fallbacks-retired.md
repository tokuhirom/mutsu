# `.subst` accepts any callable, and the last AST fallbacks are gone

`.subst` and `.subst-mutate` now call every kind of callable replacement with
the match, as Rakudo does: `&uc.assuming()`, a composition such as
`&uc o &flip`, a block with a role mixed in, and a declared sub without
parameters. Before, those died or replaced the match with nothing.

Behind it, the places marked as still running through a slow by-name or
AST-walking path were moved to compiled code. A parameter built at run time
has its `where` clause and default compiled once instead of on every call, and
an exception from a user `Cool` class's `.Numeric` now reaches the caller.
