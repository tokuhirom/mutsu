An aggregate attribute declared with `is Type` binds a container of that type,
even when the sigil would otherwise require a different role. An `@` lexical
can also use a QuantHash container such as `BagHash`.

A `proto method` body can use `self.&samewith(...)` to restart the same proto
with new arguments. These changes allow the REA `Games::Wordle` suite to pass.
