# An `await` on a user scheduler's promise keeps its place in virtual time

A scheduler with virtual time, such as `Test::Scheduler`, runs the code that
waits for an event before it goes on to the next one. A `start` block that was
waiting on such a scheduler gave its thread back, and the scheduler could go on
before the block had asked for its next event. Under load the block then missed
that event. Such an `await` now keeps its thread, as it did before.
