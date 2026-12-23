# A `*@x` filled from plain values has immutable elements

When no argument of a call is in a container, `*@x` now holds the bare values, as in rakudo: `sub f(*@x) { @x[0] = 5 }; f(1)` dies with "Cannot assign to an immutable value", and `@x[0].VAR` is the value itself. This holds for subs, methods, `multi`s and pointy blocks. One argument that is a variable, an array element or a list still gives every element a container, and so do `+@x`, `**@x` and `is copy` (#23118).

`for`, `map` and slice assignments also refuse to write an element that was bound to a value with `:=` (`my @a = 1, 2; @a[0] := 5; $_++ for @a`).
