# `.^methods`, `.^add_role` and `Attribute.container` answer as in rakudo

- `.^methods` lists methods in the order they are declared, then the
  accessors and `POPULATE`; a type made with `Metamodel::ClassHOW.new_type`
  has no `POPULATE`.
- A role added to a composed class takes effect at the next `.^compose`, and
  `.^add_parent` on a composed class is refused.
- `Exception.^attributes` lists `$!ex` and `$!bt`.
- `Attribute.container` is one container per attribute that holds the default
  value.
