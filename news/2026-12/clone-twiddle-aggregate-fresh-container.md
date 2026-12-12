# A `.clone` twiddle for an `@`/`%` attribute gets its own container

`$obj.clone(h => %y)` (or a `method clone { nextwith(:%!h, :@!a, |%_) }`)
stored the passed Hash/Array itself in the clone's attribute, so a later write
through the clone -- `$clone.h<z> = 3`, `$clone.a = (9,)` -- changed the
caller's container or the original object (#21522). Rakudo assigns the twiddle
into the clone's own container, as `new` does, and mutsu now does the same
(`coerce_provided_attr_value_by_sigil`). A typed attribute keeps its element
type on the fresh container, and an untwiddled `@`/`%` attribute still shares
its buffer with the original until either one is reassigned, as on rakudo.
Found on Dan's `DataFrame.clone`.
