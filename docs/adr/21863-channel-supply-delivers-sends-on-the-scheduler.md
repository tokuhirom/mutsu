# ADR-21863: A `Channel.Supply` tap receives later sends on the scheduler, not inside `send`

- **Status**: Accepted (approved by the maintainer, 2026-12-13)
- **Date**: 2026-12-13
- **Deciders**: tokuhirom, Claude
- **Issue**: [#21863](https://github.com/tokuhirom/mutsu/issues/21863) (REA dist Log::Any
  `t/04-asynchronicity.t` test 4, part of #21827)
- **Related**: [ADR-9900](9900-channel-supply-taps-consume-the-queue.md) (a tap is one more
  consumer of the queue; its §4 kept delivery synchronous on the sending thread, which this ADR
  revisits), [ADR-0028](0028-supply-schedule-on-deferred-tap-delivery.md) (the serialized
  per-tap drain worker, `ActLoop`, that `schedule-on` already uses),
  [ADR-0043](0043-scheduled-delivery-hop-belongs-to-the-tapped-supply.md) (where a scheduled
  hop sits in a derived chain), [ADR-0020](0020-shared-worker-pool.md),
  [ADR-0068](0068-cross-thread-container-writes-need-a-synchronized-store.md)

## 1. Context

rakudo's `Channel.Supply` (2026.11 setting, abridged) is

```raku
supply {
    my $closed = False;
    whenever $!async-notify.unsanitized-supply.schedule-on($*SCHEDULER) {
        done if $closed;
        my Mu \got = self.poll;
        if nqp::eqaddr(got, Nil) {
            if $!closed_promise {
                $!closed_promise.status == Kept
                    ?? done()
                    !! X::AdHoc.new( payload => $!closed_promise.cause ).throw
            }
        }
        else { emit got }
    }
    my int $initial-items = nqp::elems($!queue);
    while $initial-items-- {
        done if $closed;
        my Mu \got = self.poll;
        last if nqp::eqaddr(got, Nil);
        emit got;
    }
    # ... done / X::AdHoc if already closed ...
    CLOSE { $closed = True }
}
```

Two different hops are in there:

- the **backlog loop** runs in the supply body, on the thread that calls `.tap`, and takes at
  most as many values as the queue held when the tap started (`$initial-items`): a value the
  callback itself sends during the backlog arrives through a notification instead, so the
  notifications cannot pile up behind a self-feeding callback;
- every **later send** only notifies `$!async-notify`, and the `whenever` that polls for it is
  scheduled on `$*SCHEDULER` (looked up when the tap starts). With the default
  `ThreadPoolScheduler`, `send` returns at once and the tap's callback, and every stage between
  the channel and the callback, runs on a pool thread.

ADR-9900 made each tap a consumer of the queue but kept one shortcut: `send`, `close` and `fail`
call `pump_channel_taps`, which emits to the attached taps **on the sending thread**, inside
`send`. Measured against rakudo 2026.11 ("main"/"pool" says whether the code ran on the main thread,
compared through `$*THREAD.id`):

| Shape | rakudo | mutsu (main) |
|---|---|---|
| backlog sent before `.tap` | `[1 main 2 main]` right after `.tap` | same |
| a send after the tap | `3 pool`, not yet delivered when `send` returns | `3 main`, delivered inside `send` |
| `sleep 0.1` in the callback, then `close` | `[]` right after `close`, `[1 DONE]` later | `[1 DONE]` right after `close` |
| `.map(...)` stage of a send | `map pool tap pool` | `map main tap main` |
| 20 sends | in order | in order |
| `my $*SCHEDULER = CurrentThreadScheduler.new` | delivered inside `send` | same |
| `$c.Supply.list` fed by a `start` | `(1 2 3)` | same |
| `die` in the callback | "Unhandled exception in code scheduled on thread N", exit 1 | ignored, `send` goes on |
| backlog `[1 2]`, callback sends `v * 10` | at most the 2 initial values synchronously | `[1 2 10 20]` all inside `.tap` |
| two taps, four sends, `CurrentThreadScheduler` | `[A1 A2 A3 A4]` | `[A1 B2 A3 B4]` (round robin) |
| two taps, four sends, pool | races: `[A1 B2 A3 B4]`, `[A1 A2 B3 A4]` | always `[A1 B2 A3 B4]` |
| `fail("bad")` then a `quit` handler | `X::AdHoc`, payload `bad` | same |
| `fail(X::Str::Numeric.new(...))` then a `quit` handler | `X::AdHoc`, payload the `X::Str::Numeric` | `X::Str::Numeric`, unwrapped |

Log::Any's asynchronous pipeline taps a `Channel.Supply` with an adapter that sleeps, and its
test checks that the adapter has not logged right after `log` returns; in mutsu `log` (that is,
`send`) does not return until the adapter has run.

The rows that differ are exactly the "later send" hop. `$c.Supply.schedule-on($*SCHEDULER)`
already behaves like rakudo in mutsu today (`[]` right after the sends, `[x y]` and `DONE`
later), through ADR-0028's per-tap `ActLoop`. And mutsu's ADR-0028 drain already reports a
callback's uncaught exception the way rakudo's scheduler does (same message, exit 1). So the
machinery exists; `Channel.Supply` just does not use it for its own notification hop.

## 2. Decision

**A tap of `Channel.Supply` keeps draining the backlog synchronously when it starts, and
receives every later value on the scheduler that was `$*SCHEDULER` when the tap started. The
value stays in the channel queue until that scheduled consumer polls it.**

1. **Backlog: bounded by the queue length at tap time.** `channel_supply_start` keeps emitting
   the backlog on the tapping thread, but polls at most as many times as the queue held when the
   tap started (rakudo's `$initial-items`), stopping early when a poll comes back empty. A value
   sent during the backlog (by the callback or by another thread) is delivered by the
   notification it raised.
2. **Each attached tap records its scheduler** (`$*SCHEDULER` read in the producer, as rakudo's
   body reads it per tap) next to its emitter in `ChannelState::taps`.
3. **A notification, not a delivery.** `send`, `close` and `fail` no longer emit. They enqueue
   (or mark the end) and then *notify* every ready tap, the analogue of `$!async-notify`:
   - a `ThreadPoolScheduler` tap gets its own serialized drain worker, started when the tap is
     attached: an `ActLoop` over a forked interpreter (`fork_for_callback`), fed by a pump
     channel (`register_scheduled_pump`), exactly the ADR-0028 shape. Per notification the
     worker **polls the channel once** and emits what it got to the tap's emitter, or, when the
     poll finds the queue empty and the channel ended, completes the emitter (`done`, or `quit`
     with the failure). Because the emit happens on the worker, every derived stage between the
     channel and the user callback (`.map`, `.grep`, a `whenever` in a `supply` block) runs
     there too, which is where rakudo runs them (the hop is at the source boundary, as ADR-0043
     describes for rakudo);
   - a `CurrentThreadScheduler` tap is served inline (rakudo's `.cue` runs inline), but by the
     same rule: per notification, each such tap polls once, in the order the taps were attached.
     Two taps and four sends give `[A1 A2 A3 A4]`, as in rakudo: the first tap wins every value,
     the second finds the queue empty;
   - any other scheduler (a user `Scheduler`, `FakeScheduler`) gets a `.cue` of a poll-once
     thunk per notification, the contract ADR-0028 already honors for such schedulers.
4. **Competing consumption is preserved and gets closer to rakudo.** A value leaves the queue
   only when some consumer polls it: a tap's worker, `receive`/`poll`, or a react `whenever`.
   Every tap, whatever its scheduler, polls once per notification and one of them wins, as in
   rakudo. The round-robin hand-off in `pump_channel_taps` is removed altogether. Which pool
   tap wins a value is a race in rakudo too (`[A1 B2 A3 B4]` and `[A1 A2 B3 A4]` both occur),
   so tests pin only that each value is delivered once. Within one tap, values still arrive in
   queue order (one serialized worker per tap), and the tests pin that.
5. **The end of a channel.** A poll that finds the queue empty on a closed channel completes the
   emitter: `done` when the channel was closed, `quit` with
   `X::AdHoc.new(payload => $cause)` when it failed, as rakudo's body throws it, whatever the
   cause is. Today mutsu wraps only a string cause; a typed exception (`X::Str::Numeric`) is
   passed to `quit` unwrapped, and the implementation wraps it too.
6. **The ready handshake stays.** A tap is notified only once its `.tap` call has registered it
   (ADR-9900); `native_supply_mut` still notifies once after registering, so a value or a close
   that arrived during setup is picked up.
7. **Lifetime.** Closing the `Tap` detaches the emitter and drops the pump (`drop_scheduled_pump`),
   so the worker retires; completing the emitter retires it too. A worker checks that its tap is
   still attached **before** each poll (rakudo's `done if $closed`), so a notification already
   queued when the tap was closed never takes a value off the queue for a tap nobody listens to;
   that value stays for the remaining consumers.
8. **A react `whenever` is untouched.** It reads the Supply's `channel` attribute and drains the
   queue from the drive loop (`vm_react_loop`), never through a tap.

### Merge condition for the implementation

The implementation PR is merged only after the ecosystem dists that use `Channel.Supply` (at
least Log::Any, and every dist in the ledger whose sources call `.Supply` on a `Channel`) have
been run against it next to rakudo, with the result in the PR body, and before the v2.0 bug-fix
freeze (2026-12-23 JST). A dist that turns red holds the merge.

## 3. Alternatives rejected

- **Give `Channel.Supply` a `scheduler` attribute and let the existing tap chokepoint wrap the
  callbacks** (as if the user had written `.schedule-on($*SCHEDULER)`). Smallest change, but it
  is wrong in three observable ways: the backlog replay goes through the wrapped callback and
  becomes asynchronous (rakudo delivers it before `.tap` returns); the value is taken off the
  queue at send time and parked in the pump, so a `receive` after the send can no longer
  compete for it; and derived stages (`.map`) keep running on the sending thread (the ADR-0043
  residue) where rakudo runs them on the pool.
- **One delivery worker per channel** serving all its taps round robin. Fewer threads, but it
  serializes taps against each other (rakudo runs two taps' callbacks concurrently) and needs a
  second scheduling policy beside ADR-0028's per-tap drain. Taps per channel are few in
  practice; one worker per tap matches what `schedule-on` already costs.
- **Keep synchronous delivery and record a divergence.** It contradicts documented,
  dist-visible behavior (Log::Any's test spells it out) and the scheduler parity mutsu already
  has for `schedule-on`, `Supply.interval` and `Promise.then`.

## 4. Consequences

- `send` returns before a scheduled tap has run; code that relied on mutsu's synchronous
  delivery (tests written against mutsu rather than rakudo) has to wait, as it would in rakudo.
  The t/ files that pin synchronous delivery are rewritten to `sleep`/`await` the effect, not
  marked as divergences.
- A callback that dies on the worker ends the program with "Unhandled exception in code
  scheduled on thread", as `schedule-on` and rakudo do. Today mutsu ignores it; this is a
  behavior change toward rakudo.
- One OS worker per attached pool-scheduled tap while it is open (the ADR-0028 cost).
- Writes a callback makes to shared containers (`@!logs.push` in Log::Any) now come from a
  worker thread and rely on ADR-0068's synchronized stores, like every other scheduled
  callback.
- The ADR-9900 sentence "Tap callbacks still run synchronously on the thread that sends" is
  superseded for pool-scheduled taps; ADR-9900's queue-consumer decision itself stands. Its
  Status line gains "§4 delivery thread amended by ADR-21863" when this is accepted.

## 5. Open questions

- **End of program with values still queued for a worker.** rakudo exits without delivering
  them. mutsu's main-thread exit hand-over (ADR-11617) decides whether a pending `ActLoop`
  delivery runs; the implementation should match rakudo (drop) and pin it with a test.
- **`$*SCHEDULER` captured per tap vs per notification.** rakudo evaluates `schedule-on`'s
  argument once, when the tap's body runs; this ADR does the same. A program that rebinds
  `$*SCHEDULER` between sends sees no change in either implementation; not worth a test unless
  a dist depends on it.
