# An inline `:s` calls the grammar's own `ws`

An inline `:s` / `:sigspace` in a `token` or `regex` now calls the grammar's
`ws` (a `token ws` or a `method ws`) at each significant whitespace, as a
`rule`'s whitespace already did; in rakudo both are the same `<.ws>` call. A
grammar whose `ws` skips comments used to see them skipped only in its `rule`s,
so RDF::Turtle's `regex TOP {:s ...}` could not read a `#` comment between
statements.
