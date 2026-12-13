# A slang-merged lexical is bound for the whole block

A lexical that a slang's `statement` action merges into the scope being
parsed (`$*R.current-scope.merge-generated-lexical-declaration`) is now a
compile-time lexical of the whole block, as in rakudo (ADR-21813 §2.3).
An `ENTER` phaser of the block, a statement before the merge, and a
`BEGIN` after it all see it. Before, it was declared where its statement
stood, so an `ENTER` phaser reported an unknown routine and a `BEGIN`
calling it waited until the block ran (or never ran, inside a routine that
was not called).

A `BEGIN` nested in a statement that a slang action also saw now keeps its
place at parse time: the action no longer clears the note that the
`BEGIN` already ran.
