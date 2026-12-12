# The cycle collector skips strings and numbers inline

Every cycle collection traces the arrays it reaches element by element. A
string or a number has no edge for the collector to follow. Each element
still paid an out-of-line call and the lazy-Match, Pair-node, shared-box and
regex probes before the final `match` found nothing to yield.
`Value::gc_trace` now answers plain data (`Str`, every `Int` form, `Num`, the
`Rat` family, `Complex`, `Version`) from the word's tag, inline. It calls the
full trace only for a value that can hold an edge.

The `Raku-Application-Benchmarks` trie scripts keep the whole dictionary (over
100,000 strings) in an array while they build. On the 1,000-word
`trie-create` run, collections went from 259M to ~150M instructions, 3% of
the whole run (#21074).
