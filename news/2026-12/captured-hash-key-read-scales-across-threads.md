# A captured hash's key read scales across threads

`%h{$k}` and `%h<k>` on a hash captured by a `start` block used to get
*slower* with more reader threads, while `@a[$i]` got faster (#21212). The
hash read did reach the ADR-18637 snapshot path; the contention was in the
key. Pushing a `Str` key clones it, and the clone of a constant's string — or
of a local initialized from one, `my $k = 'k7'` — bumps a reference count
that every thread running the same compiled code shares. Four threads doing
that per read serialized on one cache line.

The fusion pass now folds a one-op key (`GetLocal` or `LoadConst`) into the
captured-hash read as `OpCode::KeyUpvalueAt`, which reads the key where it
lives. A local is read in place only when its `GetLocal` would have pushed a
plain clone of the slot (`get_local_fast_slot`); every other shape pushes the
key exactly as the skipped op would and continues as `KeyUpvalue`.

On the issue's benchmark (1.2M reads split over the workers, release build,
4-core container, median of 7):

| | 1 worker | 4 workers |
| --- | ---: | ---: |
| `%h{$k}` before | 0.21 s | 0.21-0.49 s |
| `%h{$k}` after | 0.190 s | 0.062 s |
| `%h<k7>` after | 0.181 s | 0.062 s |
