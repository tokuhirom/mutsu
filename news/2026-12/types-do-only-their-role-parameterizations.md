# A type does the role parameterizations it was composed with, and no others

`class C does R[Int] { }; C ~~ R[Str]` is now `False` for the type object, as it
was for an instance, and `.does`, `.^does` and dispatch on `R[Str]` agree.

A parameterization reached through another role counts. With
`role P[::T] does Positional[T] { }`, a class doing `P[Int]` is a
`Positional[Int]` and binds to `Int @x`; `5 but A` is an `R[Int]` when
`role A does R[Int]`.

`.isa` of a role is `False`, even for a class that does it. A role attribute
whose default can never fit its type (`has Int $.a = "x"`) is refused where the
role is declared, and `my class B` in the body of `class A` can no longer be
reached from outside as `A::B` (#23766).
