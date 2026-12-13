# `sum` of a lone `Buf` or `is Array` instance sums its elements

`sum(\SELF)` is `SELF.sum` in rakudo, so `sum Buf.new(1, 2, 3)` and
`sum A.new(1, 2, 3)` (with `class A is Array {}`) are `6`. mutsu answered `0`:
the routine's instance path (#21443) handled user `Iterable` classes and plain
objects, and handed a built-in list-like instance to the general routine, which
could not read its storage. The routine now sums the elements such an instance
stores -- the backing array of an `is Array` / `is List` subclass, the elements
of a `Buf`/`Blob` of any width (#21479).
