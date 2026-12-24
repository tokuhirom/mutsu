# Calls of coercion types, repeated parents, stray commas

- `Int()("5")` calls the coercion type `Int()`, which answers its argument.
- A number or a Range matches an `IO::Path` by the number its text is:
  `5.IO ~~ 5`.
- `class D is C is C` and `class D is C { also is C }` are refused: the class
  has that parent already.
- `if 1 { }, 5`, `also is A, B` and a statement that starts with a comma are
  syntax errors.
- `is export(1)` and `is export("a")` are refused: the trait takes tags.
