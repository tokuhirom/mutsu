# Callback parameters that bind the container write the array

`@a.map(-> \x { x = 7 })`, `@a.map(-> |c { c[0] = 7 })` and
`for @a -> $x is raw { $x = 7 }` now write the elements of `@a` as in Rakudo;
the first two died and the last wrote nothing. `\(x)` captures the container a
sigilless `x` names.

`@a.first(-> *@r { ... })` passes the element in a list. It used to bind `@r`
to the element itself, so writing `@r[0]` changed the array.
