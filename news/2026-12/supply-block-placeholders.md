# A placeholder in a `supply` block is refused at compile time

`sub f { supply { @_ } }` and `supply { emit $^a }` were accepted, or refused
with another message than in a `do`, `gather` or `react` block. The block of a
`supply` takes no signature, so they now die with `X::Placeholder::Block`
(#24021).

One written without a block (`sub f { supply emit @_.elems }`) reads the
placeholders of the scope around it, and `supply { emit @_[0] }` can read the
`@_` of a routine that uses it itself.
