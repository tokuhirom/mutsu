# A `gather` no longer copies its body's AST each time it is evaluated

Every evaluation of a `gather` expression built a `LazyList` that owned a deep
copy of the gather body's statements, and dropping the list freed that copy
again. The body runs from cached bytecode, so the copy was only kept for the
rare tree-walk fallback. A recursive generator such as Math::Sequences'
`strict-partitions` creates one gather per call and paid this every time.

`LazyList.body` is now an `Arc<Vec<Stmt>>`. The gather compile cache hands out
one shared body per literal, and every other kind of lazy list shares a single
empty body.

`@A000793[^36]` (a standalone copy of `strict-partitions`, callgrind, release
build with debuginfo) went from 3,046M to 2,806M instructions (-7.9%).
`@A000793[^48]` went from 2.39-2.52 s to 2.12-2.13 s wall clock (rakudo:
1.19 s). Refs #19680.
