# A built-in routine in a value stays the built-in one

`my $p = &abs; { my sub abs($a) { "mine" }; $p(-1) }` answers 1: a sub or a
`my &abs` of the scope that calls the value no longer takes its place, also for
operators (`&prefix:<->`, `&infix:<+>`) and under `.map`, `.sort` and `.reduce`
(#25866).

The error about an attribute of `role R[::T]` mixed into a value that is no
object names the argument of the role, not `T` (#25505).
