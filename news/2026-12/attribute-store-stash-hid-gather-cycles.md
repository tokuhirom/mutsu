# An attribute store no longer hides a self-referencing gather from the collector

The nightly GC-stress job (`MUTSU_GC_EVERY_CANDIDATE=1024`) failed
`gather-seq-body-oracle.t`'s "unforced self-referencing gathers are reclaimed"
check, two nights in a row: 398 of 400 `$h.g = gather { take $h }` cycles were
reclaimed, and the check wants 399.

`$obj.attr = value` also copied the stored value under the caller's `!attr` and
`.attr` env names, for a method body that reads its attribute variables after
an accessor store. Outside a method nothing reads those names, so the copy only
lived on until the next store under the same name, which was one loop iteration
later. During that time the stored `Seq` body was shared. The cycle collector
does not trace through a shared `Arc` wrapper, so a collect that landed in that
window saw the object as externally held. The object then left the candidate
buffer. Overwriting the stash later was a plain `Arc` drop, which does not offer
anything to the collector again, so the cycle leaked. With a collect at every
candidate push, every such cycle leaked.

The store now updates `!attr` / `.attr` only where they are already bound.
Under the stress cadence the oracle reclaims all 400 cycles, and a collect per
candidate reclaims them all too. The general weakness, a cycle hidden once by a
shared wrapper is never offered again, is tracked in #19779. A closure that
captures its own owner is a separate under-collect, tracked in #19778.
