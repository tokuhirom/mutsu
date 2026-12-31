# A user scheduler is told when an interval ends, and starts the blocks of a resolved promise

Two places where a scheduler written in Raku was not asked for what rakudo asks
it for.

**`Supply.interval` never cancelled.** Tapping an interval cued the scheduler,
but what `.cue` returned was dropped, so the scheduler went on ticking after the
tap was closed. An interval over a user scheduler is now a per-tap recipe
(ADR-18443): each tap has a cue and a count of its own, and `cancel` is called on
the cancellation when that tap is over: closed, ended by `done`, `last` or
`head`, or because a body died. A second tap of the same interval no longer gets
the ticks of the first one's cue as well, and `react { whenever Supply.interval }`
under a user `$*SCHEDULER`, which never cued and so hung, runs.

**A resolved promise did not go through its scheduler.** `.then`, `.andthen` and
`.orelse` on a promise that was kept or broken already ran the block at once, on
the calling thread; `Promise.Supply` and `whenever $promise` delivered at once or
on the built-in pool. When the promise belongs to a user scheduler, that
scheduler is now cued with them, as it is for a promise resolved later, and may
run its cues in any order.

Found on the way and fixed with them: `await supply { whenever $live.map(...) }`
never closed its source when the block ended, and neither did a `whenever` that
closes its own tap. A stage such as `head` that ended while its source was still
being tapped, because the source emits on another thread, now closes it too.

Tests: `t/concurrency/supply/supply-interval-scheduler-cancel.t`,
`t/concurrency/promise/promise-kept-user-scheduler.t`.
