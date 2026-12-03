# A shared hash's key reads no longer contend across threads

ADR-18637 gave a shared array's element read a lock-free path: the array's
cell publishes an immutable snapshot, validated against a mutation version
that every in-place write bumps. Its S4 left hash nodes to follow, and this
change (#19975) extends the same design to them.

Before, four workers reading one `:=`-bound hash (`%alias{$k}` in a `start`
block) took 0.46-0.55 s for 4x200,000 reads on a 4-core container. One worker
took 0.10 s for 200,000. Every read took the hash's stripe and the cell's
mutex, so the reads serialized and bounced the same cache lines between cores.
Now the four workers take 0.15-0.16 s and one worker takes 0.086 s. The
measurements are three runs each against the merge base, on release builds.

- **S1.** `HashData` carries a `snapshot_version`, bumped by
  `Trace::note_mutable_access`, which every in-place write of a hash node
  already announces. A copy of the hash starts with no counter.
- **S2.** A cell's snapshot can now hold a hash node. It is a clone of the
  `HashData`: the table is copied with its hasher seed, not rehashed.
  - The snapshot answers only a present `Str` or `Int` key of a plain hash.
  - A miss (the hash's default), an object hash, a bound entry and iteration
    stay on the locked path, so no answer changes.
  - `HashData::plain_key_read` is now the one implementation of that read. The
    interpreter's `%h{$k}` lane and the loop kernels' hash reads share it.
- **S3.** The rebuild threshold is the array's, `len / 16 + 1` slow reads.
  Copying a hash table costs a value clone per entry, as copying an array does.
- **Op.** `OpCode::KeyUpvalue` fuses a captured `%var{$key}` read with a pure
  key, the hash twin of `IndexUpvalue`.

No new kind of `unsafe` was needed: the pinned snapshot read and the epoch
retire are the array's, now shared. The CI Miri step for `value::cell_snapshot`
also runs the new threaded race between hash readers and a writer that inserts,
overwrites and replaces the slot. `t/concurrency/concurrent-shared-hash-snapshot-read.t`
covers stores, rehashing inserts and deletes racing readers, and the
visibility of each write after `await`.
