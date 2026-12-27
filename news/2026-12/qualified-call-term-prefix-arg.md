# A qualified routine name takes a block prefix as its first argument

A routine called by its package-qualified name without parentheses now takes
a statement prefix that begins a term as its first argument, as Rakudo does:

```raku
module M { our sub f(|c) { c.raku } }
say M::f supply { emit 1 }, x => 2;    # \(Supply.new, :x(2))
```

Before, this failed to compile with "Two terms in a row" for `supply`,
`react`, `start`, `gather`, `do`, `try`, `quietly`, `sink` and an anonymous
`sub`, in every position the call can stand in. The same call compiled with
parentheses, with an unqualified name, or with a bare block.

The parser may meet `Pkg::name` for a package it has not loaded, where the name
can be a routine or a constant, so it reads the name as a call only when what
follows cannot continue a term. A statement prefix is such a start: none of
those words is an infix operator or a statement modifier. A pointy block
(`Pkg::each -> $x { ... }`) is one too, except where the enclosing expression
ends at a block (`for Pkg::list() -> $x { ... }`), which keeps its block.

Still different from Rakudo after a qualified routine name the parser has not
seen declared: an argument that opens with `[`, `<`, `!`, `*`, `not` or a
declarator, and a pointy block inside another call's arguments. Each of those
can also continue a term, and telling the two apart needs the parser to know
that the name is a routine.
