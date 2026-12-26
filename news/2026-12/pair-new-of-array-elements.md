# `Pair.new` of array elements and reads of array attributes are faster

`Pair.new($key, @a[$i])` keeps the element's container as the pair's value, as
Rakudo does, but for that it used to take the general method call. It is now
answered as directly as `Pair.new` of plain values.

`.elems`, `.end`, `.sum`, `.Int` and `.Numeric` of an array or hash attribute
(`@.values.elems`, `%!h.elems`) no longer do the bookkeeping that a method
which changes the attribute needs.

Reading such an attribute through its accessor (`@.values[$i]`) no longer looks
up what `.list` of an array is.

All three are frequent in the sparse matrix code of `Math::SparseMatrix`.
