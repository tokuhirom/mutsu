# `.reduce(&[+=])` writes the elements

`@a.reduce(&[+=])`, `reduce(&[+=], @a)` and `.produce` hand a combiner that
writes its parameter the elements of `@a`, as Rakudo does. They died with
"Cannot modify an immutable Int" (#24594).

`(a += 1)`, `\a` a sigilless variable, answers the container `a` is bound to:
`(a += 1) = 9` and a block that ends in `a += 1` hand it on.

The set assignments `(|)=`, `∪=`, `(-)=`, ... write whatever `+=` writes. These
assigned nothing, without an error: `(($a (|)= 2) (|)= 3)`,
`($c ?? $a !! $b) (|)= 3`, `($a) (|)= 3`, `l() (|)= 3` with an `is rw` routine.
`temp $a (|)= 2` was a syntax error. `&infix:<R+=>($a, $b)` writes `$b`.
