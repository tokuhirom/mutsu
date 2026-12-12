# An EVAL whose CHECK rewrote `$*CU` returns the rewritten tree's value

A `CHECK` phaser inside a string `EVAL` can rewrite `$*CU`, and the `EVAL` then runs the rewritten
tree in place of what it compiled. Its value used to be `Any`: an `EVAL` unit hands its value to the
caller through the topic its last statement sets, and the restart from the tree ends the unit before
that statement runs. The restart now publishes the tree's value as the unit's own, so
`EVAL q{CHECK { ... rewrite 41 into 42 ... }; 41 .Str ~ '!'}` is `"42!"`, as on rakudo (#21225).
