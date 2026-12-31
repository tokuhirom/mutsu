# `done` from a routine no longer ends the `react` around a supply block

A `whenever` of a supply block may call a routine that runs `done`. When a
`react` read such a block, and the block read a list or another supply block,
the `done` ended the whole `react`. It now ends only the block: its `LAST`
phasers run, and the other `whenever`s of the `react` go on (#25913).
