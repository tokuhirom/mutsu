Nested `will begin` traits now join the unit's BEGIN prologue in source order.
An outer lexical's run-time initializer therefore runs after those effects and
resets their BEGIN-time value, as it does in Rakudo.
