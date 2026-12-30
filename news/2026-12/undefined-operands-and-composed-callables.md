# Type objects without a number, and the type of a composed function

`Mu (<=) (1,)` and the other set relations, `Str =~= 1`, and arithmetic or set
operators on a subclass of `Failure` are now refused, as in Rakudo.
`sprintf("%d", ...)` and `.fmt("%d")` refuse the type object of a numeric enum,
of `Bool` and of a subset such as `UInt` instead of printing 0. A composed
function (`&f ∘ &g`) and a block with a mixed-in role no longer match `Routine`
or `Sub`.
