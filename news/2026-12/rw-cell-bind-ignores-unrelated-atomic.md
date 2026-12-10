# An atomic variable elsewhere no longer blocks the rw cell bind

An `is rw`, `is raw` or `|c` argument binds the caller variable's container:
the binder promotes the caller's slot to a shared cell in place, through the
call-frame record, and nothing is written back by name at exit (ADR-19693 D1).
`caller_slot_index` refused that bind for the whole process as soon as any
atomic variable had been registered anywhere, so every rw argument fell back
to the by-name writeback route.

An atomic is a fact of its own name. The interpreter's `GetLocal` fast path
already asks the name-independent latch plus the slot's name
(`local_read_unspoiled_for`, #12120), and the JIT's inline read falls back to
that path once an atomic exists. The binder now asks the same question:
`local_read_unspoiled_by_any_name()` plus `atomic_name_possible(source)`.

Cro's HTTP client is the program that showed it: its `cas` counters
registered an atomic, and from then on every `host` / `port` / `secure`
argument relayed through OO::Monitors' `-> \SELF, | { … callsame }` wrapper,
and the `$timeout-policy is rw` of `!assemble-request`, queued a by-name
drain. Those drains are gone (#19693).

`t/concurrency/thread-lock/rw-param-binds-cell-with-atomic-elsewhere.t` pins
rw writes, `|c` relays, a private-method rw parameter, the type constraint and
the atomic itself after an atomic exists.
