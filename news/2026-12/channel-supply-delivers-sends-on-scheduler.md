# `Channel.Supply` taps receive later sends on the scheduler

A tap of `Channel.Supply` used to receive every value inside the `send` that
queued it, on the sending thread, so `send` did not return until the tap's
callback had run. rakudo drains the backlog when the tap starts and then
polls the channel once per send notification, on the `$*SCHEDULER` in effect
when the tap started (#21863, ADR-21863).

mutsu now does the same. The backlog is emitted inside `.tap`, but at most as
many values as the queue held when the tap started. Each later `send`,
`close` or `fail` notifies the taps, and each tap polls once: inline under a
`CurrentThreadScheduler`, on its own serialized drain worker under the
default `ThreadPoolScheduler` (so `.map` stages run there too), through
`.cue` under any other scheduler. A value stays queued until a consumer polls
it, so `receive` still competes for it, and the old round-robin hand-off
between taps is gone. A failed channel quits its taps with
`X::AdHoc.new(payload => $cause)` for a typed cause too, and a callback that
dies on a worker ends the program as rakudo's scheduler does.

Log::Any's asynchronous pipeline (`t/04-asynchronicity.t`) now behaves as on
rakudo.
