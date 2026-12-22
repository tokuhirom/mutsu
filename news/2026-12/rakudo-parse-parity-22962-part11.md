# The last constructs rakudo parses (#22962, part 11)

The remaining constructs in #22962 now parse, and run as they do in Rakudo
2026.11:

- `{ say & }`: a bare `&` is an anonymous code container;
- `has $.v but True`: an attribute declaration may be the first operand of an
  infix;
- `sub s will prefix { ... } { ... }`: a `will` trait on a sub or a method
  calls `trait_mod:<will>` with the routine, the block and the phase;
- `C.WHO::<a>`: a method name may end with `::`;
- `1 S, 2 S, 3`: the comma under the `S` metaoperator builds a list;
- `method a:x() { }`: the method is named `a:x<>`;
- `::T is copy` and `::T where ...`: a type capture with no variable takes
  traits and a constraint, and `.AST` renders `role R[::T (Int)]` and
  `role R[::T is copy]`;
- `sub infix:<{>`: the operator applies wherever a `{` does not end a
  statement header or an argument list;
- `(whenever $supply { ... }).close`: a `whenever` in parentheses is its `Tap`.

Mixing `S,` and `,` in one list (`1, 2 S, 3`) is
`X::Syntax::NonListAssociative`, as in Rakudo.
