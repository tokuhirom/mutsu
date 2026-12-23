# A `supply` block cleans up on every way out, in rakudo's order

When a `supply` block failed, because a body or the block died or a source quit,
its `CLOSE` phasers and its sources' `.on-close` callbacks never ran, and its
other `whenever`s went on delivering. They are now closed. Closing a tap also
drops its `done` and `quit` callbacks, which used to run when the supplier
finished later, together with the `LAST` phasers of a closed block. A quit that
a `QUIT` phaser handled no longer runs `LAST`.

Each source's `.on-close` callbacks now run when its own `whenever` ends rather
than when the whole block does, and `last` runs the `CLOSE` phasers before
`done`, as in rakudo (#23406).
