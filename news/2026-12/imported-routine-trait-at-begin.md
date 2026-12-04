# An imported routine trait runs at BEGIN time

rakudo applies every trait when the declaration is compiled. mutsu did that
only for a `trait_mod:<is>` the unit declared itself. A trait imported from a
module ran when the declaration statement executed, in the mainline. So
`use OptTrait; say "mainline"; sub f() is noop { }` printed `mainline` before
the trait's output, where rakudo prints the trait's first (#20097).

The BEGIN prologue now also places such a declaration as a BEGIN-time effect:
a routine, or a type whose methods use the trait. It does this when the unit
loads a module and the trait is not one mutsu handles itself. The `use` runs
earlier in the prologue, so the trait's handler is already there.

This also brings back rakudo's compile-time refutation for those routines.
`use OptTrait; say 1; sub f(Int $x) is noop { }; f("a")` now fails with
`Calling f(Str) will never work` before anything runs. Before, it printed `1`
first. The second case of divergence C15 is gone.
