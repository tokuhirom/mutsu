# A container stored through an alias before threads start reads lock-free again

A store made while only one mutator thread existed wrote the cell's slot
through a raw pointer, and marked the cell "escaped" first. The mark was
permanent, so every later cross-thread read of that cell took the locked
path. An array filled through a `:=` alias before any `start`
(`my $r := @a; $r[$_] = ... for ^256`), then read by four workers, took
1.74 s instead of 0.011 s on a release build (#20098).

The mark guarded nothing. Before a second mutator thread exists, nothing is
published and no other thread reads the slot, so the first locked access
after the threads start publishes the slot as the store left it. The direct
write no longer marks the cell, the `PUB_ESCAPED` sentinel is gone, and
ADR-18637 has an amendment recording that its escaped-cell exclusion no
longer has a case to exclude.
