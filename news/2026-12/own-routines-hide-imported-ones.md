# A routine of a class, block or grammar hides an imported one

After `use M`, where `M` exports a `sub f`, the unit's own `f` is what a name
means in the code around it:

- `class C { sub f { 3 }; say f; method m { f } }`, and the same in a role or
  the code blocks of a grammar. They called the module's `f`.
- `{ sub f { 3 }; EVAL 'f' }` and `{ sub f { 3 }; 'a' ~~ /a { f }/ }`.
- A plain `sub` of a class hides the `multi`s around it, and a `multi` of a
  class extends an imported family for the code of the class.
- `use M; { my class T { } }`, where `M` exports a `T`, no longer dies with
  "Undeclared routine".
