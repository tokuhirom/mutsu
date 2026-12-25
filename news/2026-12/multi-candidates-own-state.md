# Each candidate of a multi has its own `state` and `once`

Candidates whose signatures differed only in a literal, a `where` or a named parameter shared their
`state` variables, and all candidates of a name shared the result of a `once`. Each candidate now has
its own. A `once` in a block of a method runs once for each clone of that block, not once for ever.
