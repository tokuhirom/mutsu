# TRIR's after-call free-variable check no longer locks the cell

A TRIR routine keeps a loaded copy of each free variable it has read. After every call out it
asks each one's cell whether the cell still holds that copy, because the callee may have
rebound it. Each ask took the cell's stripe, locked its mutex and unlocked it. On
`bench-json-fast-encode` that happened about 930 times per document, for 5 actual rebinds, and
cost about 170k instructions per encode (6.3%).

A `ContainerCell` now keeps a second word, `bound`: the bits of whatever word its slot holds
(`src/value/cell_bound.rs`, an amendment to ADR-8069). The word is only compared, never turned
back into a value. The asker holds a reference to the value it compares against, so equal bits
mean the slot holds that very value, even for a string or an array. Every write to the slot goes
through a guard that re-syncs the word before the mutex is released. The two writes that
cannot re-sync it, `get_mut` and an escaped slot pointer, set a sentinel, and an ask that finds
the sentinel takes the locked read as before. The ask is now one atomic load.

Encode went from 2,698,470 to 2,615,873 instructions per encode (-3.1%; callgrind on a release
build, slope over N=20..80, second run). A loop of captured-variable writes costs 0.25% more,
because a guard that writes now also syncs the word.
