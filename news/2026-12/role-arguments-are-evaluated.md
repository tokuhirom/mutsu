# `does R[(1,2)]`, `does R[f(3)]` and `does R[P::K]` pass the value

The arguments of a role in a `does` clause were sorted by their spelling:
whatever held only letters, digits, brackets, commas and `::`, with a `(` or a
`::` in it, was taken for a type. `class A does R[(1,2)]` therefore bound the
parameter to a type object named `(1,2)`, `does R[f(3)]` to one named `f(3)`,
and a role with an `@` parameter found no candidate at all.

Now only what begins like a type name is read as a type, a call of a routine
is called, and a qualified name of a constant gives its value. Coercion types
(`R[Int(Str)]`) and types with a smiley (`R[Str:D]`) work as before.
