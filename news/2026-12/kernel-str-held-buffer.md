# A loop kernel holds its `Str` buffer for the whole run

`Arc::get_mut` decides whether an in-place `~=` may grow the buffer where it
stands. It locks the weak count with a compare-exchange, and on a one-byte
append that single serializing instruction cost more than everything else:
about 1.1 ms of `string-concat`'s 1.5 ms section.

A loop kernel now asks it once per run. The run's first append to an
append-only `Str` slot moves the slot's unique flat buffer out and leaves an
empty `Str` in its place. Every later append is a plain `String` push on the
buffer the run holds. The buffer goes back into its slot when the run ends
(before a bail's rollback), at every poll, and before any append the held
buffer cannot serve. No `unsafe` is involved. If something ever read the slot
while the buffer was out, it would see an empty string and trip a debug
assertion when the buffer is put back.

ADR-19681's amendment D6 records the design. An `unsafe` per-run uniqueness
proof was also built and measured: it was slower, and it narrowed the
memory-safety margin. The fastest local `string-concat@section` run went from
~1.43 ms to ~0.52 ms, against rakupp v5.9.0's ~0.97 ms on the same container
(#19681).
