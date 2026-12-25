# `for $_ { $_ = 7 }` writes the outer `$_`

A loop over `$_` runs its block on that very variable now, so an assignment in
the block stays, as in Rakudo; mutsu put the old value back. Over a value that
cannot be assigned (`for 1 { for $_ { $_ = 7 } }`) the assignment dies.

A code block in a regex also reads the `%_` of the method around it when the
method itself does not mention `%_`; it read another variable before.
