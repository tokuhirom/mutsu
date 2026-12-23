# `is default` no longer turns off the type check of the initializer

- `my Int $x is default(3) = "a"` dies with `X::TypeCheck::Assignment`, and
  `my Int() $x is default(3) = "5"` coerces, as without the trait. The value was
  stored unchecked, for `our`, `state`, arrays and list declarations too. A
  `Nil` still becomes the default (#23282).
