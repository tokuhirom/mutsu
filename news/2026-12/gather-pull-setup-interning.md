# A gather pull no longer re-interns its setup names

Each lazy `gather` pull restores where the body was written: its compunit,
its package, its `samewith` routine and its own declared names. These were
read back by name from string-keyed entries of the captured env, and each
pull re-interned them. Another part of the setup scanned every captured name
of a closure capture to find the few `$*` dynamics.

The compunit and package are now a typed `GatherOrigin` field on the lazy
list. The `samewith` keys are pre-interned symbols. The body's declared
names are memoized on its compiled code. A capture tier caches its dynamic
keys, as an overlay tier already did.

On Math::Sequences' `strict-partitions(38).map({[lcm] $_}).max`, the run
drops from 2.314G to 2.220G instructions (callgrind, release, warm). That is
about 9.5% of the call's own instructions; module load is ~1.32G of the
total. It is part of #19680. Landau's `@A000793[^48]` is still about 2x
rakudo.
