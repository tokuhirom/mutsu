# The value a mixin gives to a role's attribute is checked

`1 but R("a")` with `role R { has Int $.x }` stored `"a"`. The value that `R(v)`
gives to the role's one public attribute is now assigned as Rakudo assigns it: a
wrong type or a failing `where` clause is refused, a coercion type converts, an
`@` attribute gets the value as its one element, and a `%` attribute is a hash
built from it. The same checks apply to `$n.x = v` through an `is rw` accessor
the mixin added, and `$n.x = Nil` resets the attribute to its type.

`1 but R(Int)` names the coercion type `R(Int)`, which cannot be mixed in.
