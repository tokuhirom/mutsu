# More traits and names of declarations are judged at compile time

- `sub is rw { }`, `method is rw { }`, `sub returns Int { }`: "Missing block",
  as a trait may not stand where the name or the signature is due.
- `has $!;` and `has $/;` declare an attribute. `has @!;`, `has %!;`, `has &!;`
  and `has $.;` are refused with rakudo's messages.
- `is repr` without an argument, with an unknown name or with a value the
  compiler does not know is refused, and so is a `CStruct` class without
  attributes. `.REPR` reports every representation a class may declare.
- `module M is rw`, `enum E is hidden`, `class C is ctype("int")` and the like
  stop the program before it runs.
- `.AST` refuses an unknown trait, as `EVAL` does.
- `use experimental :cached, :will-complain, :pack` holds in the code given to
  `EVAL`.
- `has $.x is leading_docs` and `enum E is rw` are accepted.
