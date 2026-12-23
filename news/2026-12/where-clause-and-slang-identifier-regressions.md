# Two ecosystem regressions: `where` on an `@` parameter, and slang identifiers

A multi candidate such as `f(@l where { .all ~~ Pair })` read its `Seq` argument
up while its `where` clause ran, so a candidate that refused the call left the
next one with "The iterator of this Seq is already in use". The clause now sees
the cached list the parameter would bind, as in rakudo (Data::Reshapers).

A slang's `identifier` token is now asked wherever a name ends before a
non-ASCII character, so Slang::Subscripts' `$x₁`, `@y₂` and `constant bar₅`
parse again.
