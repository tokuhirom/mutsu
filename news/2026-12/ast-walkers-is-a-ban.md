# `check-ast-walkers` is a ban

The guard on hand-rolled recursive `Stmt`/`Expr` walkers (ADR-0137) counted
them per file, so a file could swap one walker for another unseen. Now every
such function fails unless `// ast-walkers: allow -- <reason>` stands above it.
The reasons of the 93 left (code generation, lowerings, walks along one path,
walks that are partial by design) moved from `scripts/ast-walkers-baseline.txt`
to the functions. An allow comment above a function that is no walker fails too.
