# A name that nothing declares takes the block of a statement

Rakudo reads a name that nothing declares as a routine, and what follows it as
the arguments. mutsu now does the same while it parses, so such a program is
refused before it runs:

- `if Foo::Bar { }`, `for 1, Foo::Bar { }` and the like say that `Foo::Bar`
  "needs parens to avoid gobbling block". A second block, as in
  `if Foo::Bar { 1 } { 2 }`, is the one of the statement.
- A name declared only further down (`for K { }; constant K = 2`) is refused in
  the same way.
- An infix behind such a name (`Foo::Bar == 5`, `Foo::Bar => 5`) stands where
  an argument is expected.
- `::Foo` of an unknown type says "No such symbol 'Foo'".
- The hint about a missing class is left out for a name in capitals (`DEBUG`).
