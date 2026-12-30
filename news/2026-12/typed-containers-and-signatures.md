# Subscripts of typed containers, subsets of enums, and introspection

- `%h[0;0]` reads a hash as a list of one, `my Array[Int] @a; @a[7;1]` is
  `Int`, and `(@a["k";0]:v)` refuses the text instead of reading row 0.
- `.STORE` of a hash with typed keys checks and coerces the keys, and
  `Set[Int].new(1).new(5)`, `.deepmap` and `.duckmap` keep the declared type.
- `S ~~ E` is true for a `subset S of E` of an enum `E`.
- `E .. 3`, where `E` is an enum or a class that inherits from `Int`, refuses
  the type object as `Int .. 3` does; warnings no longer show the internal
  name of a `my enum`.
- `.^mro` and `.^parents` of a `my Int @a` list `Array`, and `is_dispatcher` of
  a built-in operator is `True`.
- `:_` is no longer reported as a parameter's modifier; `:(+a).params[0].raku`
  is `Mu +a`; a `&` parameter takes only a `Callable` in `Signature.ACCEPTS`.
- `Match.raku` runs a `.map` that `make` left unread.
