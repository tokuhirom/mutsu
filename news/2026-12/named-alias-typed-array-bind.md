# A typed named alias checks the element type of its array

`sub s(Int :f(:@foo)) { ... }; s(:foo(Array[Int].new(1, 2)))` died with
"expected Int but got Array": the binder checked the declared type against
the parameter's own name, the sigil-less key `f`, so it compared the whole
array with `Int`. It now checks it as the `@foo` (or `%foo`) the alias binds,
the same element-type check `Int :@foo` gets, and a failure names `@foo`.
The two-candidate multi in #21287 also needs the dispatch side of #21260.
