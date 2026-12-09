# A named call builds its slurpy exclusion set only when a slurpy reads it

Binding a routine's arguments built, on every call, the set of the
signature's explicit named-parameter keys — one `String` per key, plus every
alias key down each rename chain (`:color(:$colour)` contributes both) — so
that a slurpy (`*%rest`, `*@`, `**@`) could leave those arguments alone. Only
the slurpy arms ever read it, so a signature without a slurpy built the set,
and allocated its strings, to throw it away.

The set is now a `LazyCell`, built on its first read.

On `roast/S06-signature/named-parameters.t`'s hot line
(`sub foo(:color(:$colour)) { $colour + 1 }; for ^N { $s += foo(:color($_)) }`),
callgrind slope over 20k -> 100k iterations: **23,520 -> 21,433 Ir per
iteration (-8.9%)**. Refs #7573.
