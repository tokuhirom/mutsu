# A value taken by a handler comes before what ends it

- `lazy gather { CATCH { default { take 7; .rethrow } }; die "a" }` hands out 7 and dies at the next pull. It died at once and lost the value.
- After `take 7; .resume` in a `CATCH` or `CONTROL`, the resumed code waits until the next value is asked for.
- A `take` or `emit` that nothing collects undoes `let` in a block that has a phaser.
