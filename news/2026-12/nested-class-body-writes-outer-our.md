# A nested class body writes the outer class's `our` variables

A statement in a class body nested in another class body compiled an outer
class's `our @n` as a new package variable of the inner class: its statement
chunk resolved as lexicals only the names the enclosing bodies declare `my`,
not the lexical aliases their `our` declarations make. So `class A { our @n =
5; class N { @n = 1, 2 } }` left `@A::n` at `[5]` (a scalar worked by
accident, through the bare-name fallback). A class or role body's chunk now
also treats the `our` names of the bodies around it as lexicals, unless it
declares the name `our` itself, as a `module` body compiled inline already
did.

Closes #21009.
