# A routine declared in a block belongs to that block

A `sub` declared in any nested block, `try`, phaser or branch is visible from
the top of that block and not outside it, as in Rakudo. `lazy(...)`,
`quietly(...)` and the other statement prefix words called with parentheses
right after them are ordinary calls, so an undeclared one is an error (#23324).
