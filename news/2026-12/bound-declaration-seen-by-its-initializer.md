# A bound declaration is visible to its own initializer

In `my @a := gather { … @a … }.list`, and in any `my @a := …` or `my %h := …`
whose initializer holds a closure that reads the variable, the closure saw an
empty array in place of the list the variable is bound to. It now sees that
list, as with `my @a; @a := …` (#23615).

Two bugs next to it are fixed as well: a block in a pair handed to a call,
`Map.new((a => { %h }))`, now sees a later `%h := …`, and an element assignment
to a lazy list that a closure captured is refused instead of replacing the list.
