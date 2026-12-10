# An rw argument spelled like another parameter binds the caller's slot

ADR-19693 stage 4: `sub f(Str $a, Int $b is rw)` called as `f("x", $a)` now
binds `$b` to the cell of the caller's `$a` slot, and nothing is written back
by name at exit.

The general binder used to refuse the shared cell for such a source. That
cell was installed in the callee's env under the caller's name, `a`, which
would replace the callee's own `$a`. So the write reached the caller only
through the by-name exit writeback (`rw_bindings` `("b", "a")`). When the
caller's slot can be promoted through the call-frame record, no install under
that name happens: the parameter binds the slot's cell under its own name. So
the refusal now applies only when the by-name route is taken.

The test now also pins rakudo's container semantics for this shape: the
caller sees the write during the call, after a `die`, and from a closure made
in the call.
