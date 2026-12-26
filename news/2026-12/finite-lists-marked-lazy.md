# A finite list marked `lazy` is refused where a lazy list is (#24388)

`(lazy ^2) + 1`, `(lazy ^2) == 2`, `.Set`, `(==)`, `max(@a)` and others read a
finite list marked `lazy`, or answered something wrong: with
`my @a = lazy 2, 1`, `max(@a)` was `-Inf`. They now throw `X::Cannot::Lazy`, as
Rakudo does.

`[lazy 1, 2]` stays lazy, and `[lazy gather { take 1 }][0]` is the element
instead of `(Any)`. `cmp` reads two lazy lists only as far as it needs, so
`(1 ... *) cmp (1, 2)` is `More`. `any(lazy 1, 2)` is a junction of the two
elements. `.cache` of a lazy array answers the array itself.
