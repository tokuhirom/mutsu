# A construction site stores plain scalar arguments straight into their slots

A `Class.new(k => v, ...)` site remembers its construction plan. Now, when
the kernel would store every one of the site's arguments unchanged for a
built-in scalar, the memo also keeps the slot each argument goes to. That
holds for a `$` attribute with no type, no definedness smiley and no
descriptor name. A call whose values are all `Int`, `Num`, `Str`, `Bool`,
`Rat`, `FatRat` or `Complex` clones the template and writes each value into
its slot, skipping the kernel's per-argument steps. Any other value runs the
general kernel on the same arguments, unchanged.

The `MUTSU_VM_STATS` switch is now one relaxed byte. The dispatch outcome
counter is inline and keeps its body out of line, so a run without stats
pays one byte load per record instead of a call.

Per `Dog.new` with three named arguments, 5,774 → 5,446 Ir. bench-class
under `BENCH_DET` went from 145.2M to 142.4M Ir (−2.0%).
