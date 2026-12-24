# A bound declaration is visible to its own initializer

In `my @a := gather { … @a … }.list`, and in any `my @a := …` or `my %h := …`
whose initializer holds a closure that reads the variable, the closure saw an
empty array in place of the list the variable is bound to. It now sees that
list, as with `my @a; @a := …` (#23615).
