# `R[]` as a type, `.^has_attribute` and more facts of an Attribute

- `my R[] $v`, a parameter `R[] $x`, an attribute `has R[] $.a` and a return
  type `--> R[]` now mean the role `R` without arguments, so they take an
  object that does `R`. mutsu refused every value.
- `C.^has_attribute('$!a')` tells whether the class itself declares the
  attribute.
- An `Attribute` answers `.original`, `.inlined`, `.box_target`,
  `.positional_delegate` and `.associative_delegate` (#25600).
