# Roles mixed into type objects, and binds that are refused

- `my Int $n := $y; $n := "x"` is refused like the same bind of a variable
  declared with `=`. Before, a scalar declared by a bind lost its type and took
  any value.
- A `:=` that fails, by the type of its value or because the value dies, leaves
  the variable as assignable as it was. `try { $n := "x" }; $n = 5` died with
  "Cannot assign to an immutable value", and after `try { $n := die }` the next
  `=` was taken for a bind.
- `(Int but R).new` and its like, for the core types that allocate their object
  themselves, give the object the attributes of `R` without running their
  defaults, as Rakudo does; `(Int but R).CREATE` works at all.
- `Int but R(5)` and `Int but E(1)` are `X::Multi::NoMatch`: only an object
  takes the value of a role's attribute. `Int but Str` and `5 but R()` are
  `X::Mixin::NotComposable`.
- A clone of a code object with roles mixed in keeps the attributes of the
  roles, and an accessor called on a type object with roles says that a type
  object has no attributes.
