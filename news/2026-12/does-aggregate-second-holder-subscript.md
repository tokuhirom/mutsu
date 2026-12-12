# A subscript through any holder of a composed hash reaches the role

`does` on a Hash composes the role onto the shared node (ADR-20967), but a
subscript only honoured the role's `AT-KEY` when it went through the variable
`does` was applied to. A scalar holding the same hash (`my $s = %h`), or an
attribute holding it, read the elements directly. The `Index`, `IndexArgRef` and
`IndexVarRef` ops now view a composed aggregate operand once, at the op's
entry, so `$s<A>` dispatches to the role like `%h<A>`. The view is taken at
the op entry only: the Mixin paths behind it re-enter with the plain inner
value, which a view inside them would wrap again without end.

This is a slice of #21224. The variable `does` went through is still rebound
to the Mixin view, and dropping that rebind is the remainder.
