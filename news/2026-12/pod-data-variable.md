# `$=data` holds the `=data` blocks

`$=data` was `Any`. It is now the object rakudo gives, a `Hashray`: an Array of
the texts of the unit's `=data` blocks and a Hash of the ones with a `:key`. A
module and an `EVAL` each have their own. `$=foo` and `@=data` no longer
compile: `RakuDoc variable $=foo NYI`.
