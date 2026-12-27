# A `supply` block does the same for every reader

A `supply` block now behaves the same whether a `react`, a `.tap`, an `await`
or `.list` reads it, as in Rakudo (#25018):

- `await $supply` runs the block's `CLOSE` phasers. `done` in a `whenever` no
  longer runs its `LAST` phaser there, and `last` ends that `whenever` only.
- A `whenever` nested in one that reads `Supply.from-list(...).map(...)` or
  `.grep(...)` delivers its values; they were lost.
- `whenever Promise.kept(...)` after a source that ends at once is heard by a
  `.tap`.
- A nested `whenever` whose source fails quits the block, after the values
  that came before the failure.
- A block that dies as it starts runs its `CLOSE` phasers.
- A source that dies after its reader ran `last` no longer quits the reader's
  block, and `LAST` gets the value `last` stopped at.
