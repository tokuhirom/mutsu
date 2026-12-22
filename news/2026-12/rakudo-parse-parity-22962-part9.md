# More constructs rakudo parses (#22962, part 9)

More of the constructs in #22962 now parse, and run as they do in Rakudo
2026.11:

- empty statements in a semilist: `(1;;2)` is `(1, Nil, 2)`, `(;)` is
  `Nil`, and `@a[1;;2]` has a `Nil` dimension;
- `True'x`, `now'x` and `lazy'x` are single identifiers, not the term or
  prefix followed by a quote;
- `do if 1 { } <=> 1`: an `if` with no `else` no longer takes the space
  after its block, so an infix that starts with `<` or `[` applies to the
  `do`;
- `my @a is dynamic is default(1)` and `my @a is default(1) will enter { }`:
  `.AST` keeps the written order of `is dynamic` and `will` traits beside
  the others.
