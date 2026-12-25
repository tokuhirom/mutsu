# nextwith to a parent's multi, and literal parameters

- `nextwith` and `callwith` reach a parent class's `multi` for the arguments
  they hand on when none there takes the call's own; they gave Nil. When nobody
  takes the arguments the call dies with `X::Multi::NoMatch`, as in Rakudo.
- That exception lists each candidate of a method under its own class.
- `infix:<||>(0, { 5 })` and the routines of the other logical operators call a
  Callable operand, only when they need it, and leave a WhateverCode alone.
- A literal parameter `0` takes `False`, an enum element and an instance of an
  Int subclass with that value; `NaN` and `+Inf` are literals too.
- `X::TypeCheck::Binding::Parameter` answers `.symbol`; `{ $x R=> "a" }` is a
  Hash; `&(* == 42)` is a finished WhateverCode; a generated proto shows as
  `(|)`.
- A type capture `::T` given an itemized argument (`f(Int.item)`) names the type
  of what the item holds; inside a nested block it was `Package`.
