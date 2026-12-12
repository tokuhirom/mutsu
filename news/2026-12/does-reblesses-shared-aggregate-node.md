# `does` on an Array or Hash is seen by every holder

`@a does R` used to build a `Mixin` wrapper and rebind only the variable it
was applied through, so another holder of the same array (a `$s = @a` made
earlier, `$y` after `$x does R`, a closure's captured variable, an
attribute reached through its accessor) still saw a plain `Array`, although
a `push` through either reached both. Rakudo reblesses the object itself.

ADR-20967 slice 2 stores the composition on the shared node instead: `does`
composes onto the node's current composition (so `Array+{Q}+{R}`
accumulates, and an earlier role's attribute values stay live) and writes
the layers into the node's slot. Method dispatch, type checks and
smartmatch, `.^name` and the other `.^` meta calls and an assignment's
`STORE` view a value holding a composed node as
the `Mixin` it now is, so `$s.^name` is `Array+{Q}` and `$s.q` dispatches.

`.clone` of a composed array or hash keeps the type and, as rakudo's
shallow `Array.clone`/`Hash.clone` does, shares the role attributes'
containers with the original. List assignment, `.List`, `.Array` and slices
still build plain new objects.

The variable `does` went through is still rebound to the node's current
view, because the subscript, assignment and mutator paths keyed on a
variable name read a `Mixin` there. Teaching them (and subscripts through
a second holder) to view a composed node, then dropping the rebind, is
#21224.
