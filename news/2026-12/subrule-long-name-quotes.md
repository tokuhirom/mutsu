# Calls of `x:sym«>»`, `x:sym('b')` and `class A:ver«1.3»` parse

A regex can call a rule whose name has a colon pair in every spelling Rakudo
takes: `<x:sym«>»>`, `<x:sym('b')>`, `<x:sym["b"]>`, and with arguments,
`<x:foo<b>("a")>` and `<x:foo<b>: "a">`. Only `<x:sym<b>>` and its `«»` form
without an angle bracket in it worked; the others were "Unable to parse regex"
or an undeclared routine `sym`.

The `:ver`, `:auth` and `:api` of a package declaration can be written with
`«»`, `<<>>` and `[]` too.
