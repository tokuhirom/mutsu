# A `Nil` in the elements of an `@` or `%` attribute

- A `Nil` assigned into an `@` or `%` attribute becomes the attribute's default
  or the type object of its element type, as in a variable:
  `class C { has Int %.h = a => Nil }` holds `{a => (Int)}`. This covers
  initializers, constructor arguments, accessors, `bless` and `.clone` (#23304).
- A lone `Nil` assigned to a hash dies with `X::Hash::Store::OddNumber`, and so
  does a lone scalar given for a `%` attribute (#23304).
- The default of an `@`, `%` or `&` parameter must do the role of the sigil:
  `sub f(%h = Nil) { }; f` dies (#23304).
- `our %h{Int} = "a" => 1` checks its keys (#23304).
