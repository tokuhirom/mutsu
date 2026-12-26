# `.reduce(&[+=])` writes the elements

`@a.reduce(&[+=])`, `reduce(&[+=], @a)` and `.produce` hand a combiner that
writes its parameter the elements of `@a`, as Rakudo does. They died with
"Cannot modify an immutable Int" (#24594).

`(a += 1)`, `\a` a sigilless variable, answers the container `a` is bound to:
`(a += 1) = 9` and a block that ends in `a += 1` hand it on.
