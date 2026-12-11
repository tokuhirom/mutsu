# A LAST phaser sees a fresh body lexical when its declaration did not run

A loop's `LAST` phaser runs in the last iteration's lexical scope. mutsu carries
each body-level `my` to the phaser through a hidden capture bound when the
declaration runs. An iteration that left before the declaration (`last;` above
`my Int $pos = 1;`) therefore showed the phaser the previous iteration's value,
or `Any` on the first iteration, where rakudo shows a fresh, uninitialized
variable: the type object `Int`, an empty Array or Hash, or the `is default`
value.

Each iteration now first binds the capture to a fresh container declared like
the variable (same type and traits, no initializer). A `state` variable is one
container across iterations and keeps its value. Only loops with a `LAST`
phaser pay for this.

Digest::BubbleBabble's `decode` runs `last if +@bytes < 5;` before
`my Int $pos = $i * 6;` and passes `$pos` to an `Int $pos` parameter in its
`LAST` phaser; that binding no longer fails with `expected Int but got Any`.
