# `my (:$x, :$y) := …` binds a signature

A declarator list with a named element, a `|c` or a slurpy hash now binds its
right-hand side the way a call binds arguments. Attributes of an object
(`my (:$key, :$value) := $pair`), defaults, slurpies, sub-signatures and
`is copy` work, and an unexpected, missing or mistyped argument is an error.
