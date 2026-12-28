# Redeclaring an imported routine or variable is an error

`use Test; sub ok { ... }` kept both routines and called the imported one. A
scope that declares a routine or a variable of the name that a `use` or an
`import` put in it now stops with `Redeclaration of symbol '&ok'`, as rakudo
does, whichever of the two stands first. A `multi` still adds a candidate to an
imported `multi`, and a nested scope can still declare the name for itself
([#25187](https://github.com/tokuhirom/mutsu/issues/25187)).

What `module K { use M }` imports is no longer listed as a member of `K`.

A module with a `sub EXPORT-ALL` no longer counts as one with an `EXPORT` hook.
