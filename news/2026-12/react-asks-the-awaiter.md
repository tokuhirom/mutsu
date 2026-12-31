# `react` hands its block to `$*AWAITER`

Rakudo's `react` is `$*AWAITER.await` of an `Awaitable` that holds the block.
mutsu ran the block inline, in the frame around it, so an awaiter the program
bound was never asked and could not wait in its own way, or refuse to wait.

A `react` now always compiles to a block of its own, the same kind as that of a
`supply`. Without an awaiter of the program's own, the waiting thread runs the
block and its event loop, as before. Otherwise the awaiter gets a
`Rakudo::Internals::ReactAwaitable`:

- the block runs when the awaiter awaits it or subscribes to its handle, and not
  at all when the awaiter does neither;
- `subscribe-awaiter` taps the block as a supply and does not block;
- awaiting it with `Awaiter::Blocking` runs it on the thread that waits;
- what the awaiter dies of becomes `X::React::Died`.

What else changed with the one form, all as on rakudo:

- the `CLOSE` phasers of a `supply` block run last one first (those of a `react`
  did);
- a `CLOSE` phaser that dies does so as `X::React::Died`, also when the block died
  before it, and a `done` in one ends the phaser;
- a `state` variable of a `react` block in a routine starts anew with each call of
  the routine;
- a `supply` block could stop with an internal error in a debug build when it read
  its own variable after a `whenever` had captured it.

Tests: `t/concurrency/supply/react-asks-awaiter.t`,
`t/concurrency/supply/supply-close-phasers-run-last-first.t`.
