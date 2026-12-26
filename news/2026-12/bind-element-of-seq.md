# `@a.reverse[0] := 5` no longer damages the array

A Seq has no element slot that `:=` could replace. mutsu wrote an internal
marker pair into the array the Seq was made from; it now throws `X::Bind`, as
Rakudo does, and so do a Range, a number and a string. Stores below an element
of a Seq (`@a.reverse[0][0] := 5`, `@a.reverse[0]<b><c> = 5`) work.

`.++ for @a.sort(&by)` with a routine in a variable no longer dies: it changes
the items when `&by` compares two of them, and copies when it takes one.
