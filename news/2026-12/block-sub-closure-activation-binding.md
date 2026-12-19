# Closures in a block-declared sub see the block's variables

A closure created inside a `sub` declared in a block now closes over that
block's variables when the sub is called by name in a program that also uses
`CALLER::LEXICAL::` (for example through Test's `cmp-ok`). Before, the
closure took a same-named program-scope variable instead: `{ $i++ }` stepped
the outer `$i`, and `{ $i = 7 }` died with "SetUpvalue: the by-name binding
of `i` is not the captured cell" (#22750).
