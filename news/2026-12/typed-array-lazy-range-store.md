# A typed array stores an unbounded range lazily

`my Int @t = 1..*` and `my Int @u = |(1..*)` died with "Type check failed for
an element of @t; expected Int but got Range (1..Inf)". The declaration's
type check runs before the `@` store and saw the whole range, or the slip
around it, as one element. Rakudo stores it lazily and checks each element
as the array reaches it.

The type check now passes an unbounded range, and a one-item slip of a lazy
list, through to the store, as it already did a lazy list. The store makes
it the array's lazy tail (ADR-19760), and the tail checks every element it
reifies: `my Str @s = 1..*; @s[0]` still fails, at the read. A native array
(`my int @n = 1..*`) still refuses a lazy range (#20119).
