# A shared array written through a parameter reads lock-free again

ADR-18637 lets threads read a shared captured array or hash lock-free from a
snapshot, and makes a reader fall back to the locked path once a write
invalidates that snapshot. An in-place write that does not go through the
container's cell, such as an element store through a routine parameter
(`sub store(@a, $i, $v) { @a[$i] = $v }`), left the stale snapshot
published. The cell still held the same node, so nothing removed the
snapshot, and the rebuild saw a snapshot already there and gave up. One such
write therefore kept every later read on the locked path: 1.2M reads by four
workers took 1.65 s instead of 0.009 s. A stale snapshot is now rebuilt once
enough slow reads pay for the copy (#20098).

`MUTSU_VM_STATS` also reports the snapshot counters now
(`cell-snapshot-array`/`cell-snapshot-hash`: slow reads, rebuilds, copied
entries, rebuild time). With them, the `len / 16 + 1` rebuild threshold was
measured on ParaSeq, the Supply tests and the snapshot races; it stays.
