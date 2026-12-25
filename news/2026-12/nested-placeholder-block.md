# A nested block that wants an argument dies in every position

`sub g { { { $^x } } }` ran the inner block without its argument. It now dies with
"Too few positionals passed", as it did one level up (#23700).
