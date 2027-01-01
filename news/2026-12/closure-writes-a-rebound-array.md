# A closure writes the array that its variable is bound to now

`my @al := @a; my &w = { @al[3] = 1 }; @al := @o; w()` wrote `@a` and bound
`@al` to it again. The element is now stored into `@o`. The same holds for
slices, `:=` of an element, `temp`, and hashes. An element deleted in a closure
(`{ @al[0]:delete }`) no longer cuts the variable off from a later `@al := @o`.

A closure that a method of a parent class returned works on the attribute of
that class, also when the child declares a private attribute of the same name:
`cas $!v`, `$!v⚛++`, `$!v ⚛= 5` wrote the child's attribute, `$!v++` counted
from the child's value, and the type of the child's attribute was checked. In a
role mixed into a value (`7 but R`) the atomic operations of such a closure
found no attribute.
