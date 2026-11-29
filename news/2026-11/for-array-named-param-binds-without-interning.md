# A loop over an array binds its named parameter without interning it

A `for @a -> $x { ... }` loop whose body can observe how `$x` is bound (any
method call does) binds the parameter in the env and marks it readonly for
every item. The general loop driver did that by name: each iteration interned
the parameter's name again for the readonly mark, through the thread-local
intern table (~150 instructions), and rebuilt the list of `%`-sigil
parameters that keep a QuantHash value as a fresh `Vec<String>` (~40). The
parameter's symbol is now the chunk's pre-interned constant, taken once per
loop, and the `%`-parameter list is built once and republished only when an
iteration finds it changed.

The per-iteration source-variable writeback and multi-parameter sever calls are
inlined, so a loop with nothing to write back or sever pays their one test, not
a call. The `save_for_param` / `restore_saved_for_param` pair moves out of
`vm_for_loop_body.rs` into `vm_for_loop_param_restore.rs`.

On `for @a -> $a { $checksum += $s.chars }` over 4,000 items, the instructions
attributed to interning, the thread-local intern table and the `Vec<String>`
dropped by about 195 per iteration (callgrind, profiling build).
