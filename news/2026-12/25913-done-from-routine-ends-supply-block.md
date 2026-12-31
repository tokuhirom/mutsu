# `done` in a routine ends the supply block for its `await` and its `react`

A `done` that a routine called by a `whenever` raises (`sub finish { done }`)
ended the loop that drives a `supply` block without resolving the promise, so
`await $supply` never returned. In a `react`, it ended the whole `react`
instead of the supply block the routine belongs to. Both now end that block
only, also from a `LAST` or `QUIT` phaser. Reported by FCO, found with
nats.raku (#25913).
