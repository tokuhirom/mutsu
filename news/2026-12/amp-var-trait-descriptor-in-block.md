# A variable trait's custom descriptor reaches a `&` variable in a block

A user `trait_mod:<is>` that binds a custom container descriptor onto a
variable (`nqp::bindattr($v.var, Scalar, '$!descriptor', ...)`, as
Trait::Traced's `is traced` does) worked for a `&` variable at the top level,
but not for one declared in a block or a routine:
`{ my &f is traced = { ... } }` never reported the assignment.

The BEGIN prologue lifts such a declaration's trait onto a static cell, and
every entry clones the cell's descriptor into its own container. For a `&`
variable the trait handler now gets a Scalar container to hook, the copy back
into the static cell hands the hooked descriptor over (a `&` bind carries the
code object, not the container), and each entry's declaration clones it, as a
scalar's does.

Trait::Traced 1.1.1's `t/04-variables.t` now passes all 32 tests, as on
rakudo.
