# The loop that ends a routine no longer sinks what its body answers

`sub f { for ^3 { try-it($_) } }; f` died when `try-it` answered an unhandled `Failure`, and ran the lazy `Seq` that
the loop body ended in. In Rakudo a loop that is the last statement of a routine, or of a block whose value is taken,
drops what its body answers without sinking it. mutsu now does the same for `for`, `while`, `until`, `loop` and
`repeat`, in the modifier forms too, and for the last statement of a class or module body.

`sink { ... }` now sinks what its block answers: `sink { (1, 2).map(&say) }` printed nothing.

A loop that another statement follows, one that ends the program or a bare block, and one in a routine that returns
`--> Nil` still sink it.
