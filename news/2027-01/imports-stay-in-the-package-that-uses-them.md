# An import of one package no longer replaces its sibling's constant

In a module file with several packages, a `use` inside one of them gave its
names to all. `module A { use M }; module B { constant KV = 3; our sub b { KV } }`
answered the `KV` of `M` from `B::b()`, as did a constant of the file itself.
Each package now has the names it declares or imports.
