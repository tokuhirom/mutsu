# A `Map` keeps its elements from every `:delete`

`$map{*}:delete:kv` and `$map{"a" xx 2}:delete:p` took the elements out of an
immutable `Map`. They are refused now, as the plain `:delete` was. So is
`:delete:exists` on a `Map`, a `Pair`, a `Set`, a `Bag`, a `List`, a `Seq`, a
`Range` and a `Buf`, which answered `True` and removed nothing, and `:delete`
with `*-1`, a range or a `Rat` on a `Seq` or a `Range`, which answered `Nil`. A
`:delete` that names no element (`(1, 2)[()]:delete`,
`set("a"){"z"}:delete:exists`) is refused by none of them.

Other adverbs of a one-dimensional subscript answer as Rakudo does:

- `$buf[1..*]:exists` and `5[1..*]:exists` end.
- In a closure, `x[0]:kv` and `x<a>:v` read the value of an outer sigilless `x`
  that holds a number or a `Pair`. They answered `Nil` and `()`.
- `set("a"){*}:exists` asks about each key, and `:exists:kv` and `:exists:p` of a
  `Set`, a `Bag` or a `Mix` answer keys with their Bools.
- `:!v`, `:!kv` and `:!p` report a missing byte of a `Buf` or element of a native
  array as its zero, a missing key of a `Set` as `False`, of a `Bag` as `0` and of
  a `Map` as `Nil`, and a place before the first one as an `X::OutOfRange`.
- `$pair{*}:kv` has the pair's entry, and `$pair{1}` is `Nil`.
