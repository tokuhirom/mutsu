# `.map` on an expression-result Seq skips the method probe chain

A `.map` call on a Seq that an expression just produced, such as
`@point.kv.map(-> $i, $p { ... })`, now builds its deferred map directly
at the call site. Before, the call compiled to a plain `CallMethod` and went
through the whole probe chain on every call: the receiver probes, the Seq
consumption step (which looks the method up in several method-table rows),
the method-table `map` row, and two more copies of the elements.

The new lane admits only calls that every step of that chain would pass
through unchanged. The callback must be a code object, with no adverbs. The
receiver must be a plain, non-lazy, uncached Seq that already holds its
elements or still has its unread pure cursor (`@a.kv`, `List.values`). There
must be no user override of `map`, no wrap chain and no `^find_method`. The
result is the same deferred Seq, so the callback still runs at consumption,
and the receiver is still consumed.

On a two-element `@pt.kv.map(...)` in a loop this saves about 14k
instructions per call (66k → 52k).
