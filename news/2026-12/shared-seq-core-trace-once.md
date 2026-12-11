# A Seq core shared by several handles is traced once

Several `Seq` handles can share one reification core: a `.cache` or `.List`
view, a `$`-store retag, and since the lazy `xx` repetition every repetition of
an existing gather (`$seq xx 2`). Each handle traced the core's edges on its
own, so the cycle collector saw every edge once per handle. That phantom edge
underflowed trial deletion, which `MUTSU_GC_VERIFY` reports as a panic, and the
nightly GC-stress run failed on `t/collections/lazy-seq/gather-repeat-lazy.t`
(#21006). The core's edges are now traced only while a single handle owns it,
the same rule every other shared `Arc` wrapper follows, and the shared core is
noted so its holder is traced again once it becomes unique.
