# A tap of an on-demand supply is connected before its producer runs

Two parts of the Supply machinery registered the consumer's tap on the
producer's emitter only after the producer had returned:

- a `.map` / `.grep` / `.head` stage over an on-demand or channel-backed
  source;
- an explicit `Supply.on-demand(&producer)`.

A producer that emits from another thread can run its whole stream inside
that window. That covers a `Supply.interval` act loop under load, and a
producer that awaits a `start` block. Every value then reached a supplier
with no tap and was dropped. The `done` arrived alone, so
`Supply.interval(0.01).head(3).map(* + 10).list` answered `()`. Sometimes
the `done` fired before the consumer's done callback existed, and the
consumer waited forever (#19854).

Rakudo connects the consumer first, and so does mutsu now: the tap and its
done callback go onto the emitter before the producer runs. A value the
producer emits synchronously reaches the consumer through that tap alone,
exactly once. Under a CPU-saturating stress run, the issue's test file went
from 5 failures in 400 runs to none.
