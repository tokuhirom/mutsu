# Slices hand out containers for elements that do not exist yet

`$s<a b> X+= 2`, `for $s<a b> { $_ = 1 }`, `$s<a b>».push(1)` and
`%h<a b>.map({ $_ = 1 })` create the elements, and the collections on the way,
when `$s` or the elements do not exist. mutsu handed out plain `Any` values and
the writes died or were lost. The same holds for an element reached through an
attribute, and for `$p++` on an `is rw` parameter bound to a missing element
(#23297).

The elements of a Buf and the weights of a BagHash, SetHash or MixHash are
written through a `for` loop, `:=`, `AT-KEY`, an `is rw` parameter and the
assignment metaoperators. A Buf refuses a value that is no integer with
rakudo's message, `$buf[*]` lists the bytes, and `my \x = @a[0;0]` binds the
element's container (#23277).

An undefined left element of `X~=` starts as the empty string, and of the other
`X OP=` / `Z OP=` as the operator's own value without arguments.
