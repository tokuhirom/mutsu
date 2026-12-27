# An `our` routine is known by its qualified name

A routine declared `our` in a package is now known to the parser by its
package-qualified name, so a call of it without parentheses takes its arguments
like a call of a routine declared in the scope, as in Rakudo:

```raku
module M { our sub f(|c) { c.raku } }
say M::f [1, 2], 3;      # \([1, 2], 3)
say M::f <a b>, 3;       # \(("a", "b"), 3)
say M::f !True, 2;       # \(Bool::False, 2)
say M::f not 1;          # \(Bool::False)
```

Before, the parser read a qualified name it had not classified as a call only
when the next token was on a short list of argument starts, because the name
could be a constant of a package it had not seen. An argument that opens with
`[`, `<`, `!`, `*`, `not` or a declarator was then read as a continuation of a
term: a subscript, a comparison, or "Two terms in a row".

The name is recorded when the declaration is parsed (`our sub`, a typed
`our Int sub`, `our proto`), composed with the `unit` package and the package
blocks around it. The module scan a `use` runs hands the names on, so the
routine is known in every file that loaded its module, directly or through
another module, whether or not it is exported.

A call written before the declaration, or in the routine's own body, and a
routine of a package built at run time are still read by the rules for an
unknown name.
