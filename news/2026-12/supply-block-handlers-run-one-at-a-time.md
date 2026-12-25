# A supply block's handler runs to its end before the next one starts

What the body of a `whenever` sends to a `whenever` of the same block now waits
until that body has returned, as in Rakudo: a value it emits to a sibling's
source, the `done` or `quit` of its own source, or the values of a cold supply
it listens to with a nested `whenever`. mutsu used to run the other handler in
the middle of the first (#23406).

A `CLOSE` phaser runs only when it is written in the `supply` block itself, not
in a `whenever` or another block inside it, and it runs after the block's
`done` in the cases where Rakudo has it so.
