# `::('@a')` of an array a block sub shares iterates its elements

A `sub` declared in a block that sees one of the block's `@`/`%` variables
makes the block hold that variable in a shared cell. Looking the variable up
by name, `::('@a')`, returned that cell itself, so `for ::('@a') { ... }` saw
the whole array as one item (#20305).

The lookup now reads through the cell, as a direct `@a` read does. roast's
`S03-junctions/autothreading.t` builds such names at run time (`::("@$junc\-true")`).
It needed this fix before `Test::Util` could load at parse time (#20166).
