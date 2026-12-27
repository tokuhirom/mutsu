# List methods of `(|@a)` hand out the elements' containers

`for (|@a).List { $_ = 0 }`, and the same with `.reverse`, `.sort`, `.flat`,
`.head(2)` and others, writes the elements of `@a`; it died with "Cannot assign
to an immutable value". An Array or a Hash that a method answers can be
assigned to: `$pair.key = 3` for an Array key, `([1], 2).head = 5`.
