# A pure built-in method on a scalar runs its row directly from the site lane

`$s.chars`, `$i.abs`, `$n.floor` and every other pure built-in method on a
`Str`, `Int`, `Num`, `Rat`, `FatRat`, `Complex` or `Bool` receiver were
answered by the method-site lane through the general row dispatcher, whose
steps act only on other receivers: named-argument binding, the container
leaf-read stripe and read snapshot, the `IO::Path::Parts` iterator delegation
and the native-array retype. The lane now calls such a row's handler directly
(`method_table::invoke_on_inert_scalar`), keeping the render-overflow check,
and it asks the method table whether the receiver shape has the row only when
its per-site memo misses.

Separately, `is_flat_ascii` (every `.chars` and grapheme-index build) looked
for `"\r\n"` with a substring searcher; a byte scan for `\r` now answers the
common string with no CR.

`$n.chars` in a loop: 2,299 → 2,023 instructions per iteration;
`benchmarks/bench-class.raku` 1,193.4M → 1,178.9M (profiling build,
callgrind, same main).
