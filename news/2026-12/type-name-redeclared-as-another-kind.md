# A type name declared twice in one scope is refused whatever the declarator

- `class S {}; subset S of Int` dies with `X::Redeclaration`, as two classes of
  one name do. This covers `class`, `role`, `subset`, `enum` and a sigilless
  `constant` (#23323).
