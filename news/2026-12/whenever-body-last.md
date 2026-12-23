# `last`, `next` and `die` in a `whenever` body stay with the `whenever`

In a `supply` block, `last` in the body of a `whenever` left the loop that was
emitting the value instead of ending the `whenever`, so no `LAST` phaser ran and
the supply never finished. It now ends that `whenever`: its `LAST` phasers run
and the supply is done once its other sources are. `next` and `last` also work
while a `Supplier::Preserving` replays its stored values and over
`Supply.interval`, where they were errors. A `die` in the body quits the supply
only; a `CATCH` around the code that taps or emits no longer runs as well. After
`done` in a body, the source's own `done` no longer runs `LAST` and the `done`
callback a second time (#23401).
