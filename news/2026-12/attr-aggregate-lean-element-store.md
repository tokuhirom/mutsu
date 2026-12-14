# A plain attribute element store or step takes the lean lane

After the attribute slot's prologue has refreshed it from the instance's
cell, the slot holds the attribute's own `Hash` or `Array` node. A plain
`%!h{$k} = v`, `@!a[$i] = v` or `%!h{$k}++` now writes into that node in
place through the lean element-store and step lanes that a declared `%`/`@`
local already used (`try_lean_attr_element_store`,
`try_lean_attr_hash_incdec`). Anything those lanes decline (a typed or
defaulted container, a bound element, a second mutator thread, a user
`postcircumfix`) still runs the general store (#18356).

Release build, callgrind instructions per method call (the call itself is
about 9.7k): `%!h{$k} = 1` 37.2k -> 13.6k, `%!h{$k}++` 18.5k -> 13.1k,
`@!a[0] = 1` 14.9k -> 13.2k.
