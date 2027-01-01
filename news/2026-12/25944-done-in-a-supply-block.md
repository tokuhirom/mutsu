# `done` in a supply block that reads another supply block

`supply { whenever inner() { say $_; done } }` ran its `whenever` for every
value that `inner()` replays, also after the `done`. The block ends at the
`done` now, and gets no later value (#25944). `LAST` phasers no longer run
after a `done`, in a `supply` block or in a `react`: the source did not end.
