# An inherited `method BUILD` runs once per class

A `method BUILD` (a method, not a submethod) declared in a parent class is
inherited in rakudo. The BUILDPLAN finds it on every class of the MRO, so it runs once per
class, and a class whose BUILD is found (even inherited) does not initialize
its own attributes from the named arguments. mutsu ran it once and still
initialized the child's attributes: `class Q is P { has $.b }` with
`P`'s `method BUILD(:$!a)` gave `Q.new(a => 1, b => 2).b` as `2` instead of
`(Any)`. The construction plan now adds a step for each class that inherits a
`method BUILD` (as #20791 did for `TWEAK`), the inheriting layer's attributes
count as BUILD-owned, and `.^BUILDPLAN` lists the inherited `BUILD`/`TWEAK`
for the subclass (#21182).
