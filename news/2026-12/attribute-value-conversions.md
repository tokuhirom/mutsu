# Attributes convert and check every value they are given

- `has int $.f` refuses a value that does not unbox to the native type, and
  `has int8 $.f` wraps one, for a constructor argument and an initializer as
  for an assignment. `C.new(f => "3")` stored the string (#23338).
- A hash attribute with a key type (`has %.h{Int}`) checks its keys, and
  elements declared with a coercion type (`has Str() @.a`) are converted.
- `C.new(h => bag("a"))` stores a Hash in a `%` attribute.
- `self.bless` coerces and checks an attribute's initializer.
- `my Str() @a` is an `Array[Str(Any)]`, the name rakudo gives it.
- A `Nil` default is refused by an `@` or `&` parameter.
