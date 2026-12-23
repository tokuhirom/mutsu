# A `&` variable holds only a Callable

- `my &f = 5`, `&f = 5`, `my &f := 5`, `constant &f = 5` and an attribute
  `has &.f` given `5` die with a type check error instead of storing the value
  (#23303).
- `Nil` assigned to a `&` variable or attribute resets it to its default or to
  `Callable` (#23303).
