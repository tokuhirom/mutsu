# A `use` in a `BEGIN` or `INIT` block imports into that block only

`BEGIN { use Test; 1 }` imported `Test` into the whole unit. A later
`my proto sub skip` of the program then died with "Redeclaration of routine
'skip'" (#20312). The same happened for a `use` in a `do` block of a
`BEGIN`, and for an `INIT` block.

There were two causes:

- A block-form phaser's body was compiled inline into its enclosing code. It
  had no block scope of its own to roll its imports back out of the routine
  registry. It now gets one.
- An import that runs at parse time kept its multi families on the registry,
  which is meant only for the program's own top-level `use`. A `use` inside a
  block that runs at parse time now binds them in its block's lexical set too.

A statement-form `BEGIN use M;` still imports into the enclosing scope, as in
rakudo.
