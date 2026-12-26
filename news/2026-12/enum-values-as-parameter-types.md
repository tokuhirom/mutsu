# An enum value or a constant works as a parameter's type

`enum Shape <circle square>; sub f(circle $x) { }` refused `f(circle)`: only the
form without a variable (`sub f(circle)`) was checked against the value. The
named form now works in subs, methods, blocks, loops and multis, for constants
bound to a value too, and its error reads as Rakudo's does (`Constraint type
check failed in binding to parameter '$x'; expected Shape::circle but got
Shape::square`). `multi f(circle)` next to `multi f(Shape)`, which v2.0.0
reported as ambiguous, picks the value's candidate again.

A few neighbours were fixed with it:

- A coercion may name its types through constants: `constant K = Int;
  sub f(K() $x)`, also as a return type, on a variable and on an attribute.
- `S[Int]` for a type that takes no parameters is refused inside a `module` or
  `package` as it is outside. A plain type of the same name in another scope no
  longer makes a parametric `role S[::T]` look like one.
- `%h{&say}`, `%h{* + 1}`, `%h{/a/}` and `%h{Nil}` warn on a store and a delete,
  not only on a read, and a regex is the empty key it is in Rakudo.
