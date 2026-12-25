# `where` on named parameters no longer slows the call down

A sub with a named parameter that has a `where` clause (`:$x where * > 0`), or a
`where` on a positional next to named ones, now binds in the light call frame.
Defaults and clauses still run from left to right (ADR-23784, #22802).
