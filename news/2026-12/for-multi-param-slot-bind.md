# Multi-parameter `for` loops bind their parameters straight into slots

A `for` loop with several parameters (`for @a.kv -> $i, $v { ... }`) used to
hand each batch to a compiled bind prefix: a `.elems` method call for the
arity check, an index, a `my`-style declaration and a readonly mark per
parameter. On top of that, the driver unmarked and re-marked every name in the
env on every iteration. An empty two-parameter body cost about 30k
instructions per iteration, ten times a one-parameter loop.

When every parameter is a plain required `$name` and the body reaches the
parameters only through their slots, the VM now binds each batch element by
element into fresh hidden slots, and there is no bind prefix. "Only through
their slots" means the body creates no closure, routine or regex and makes no
symbolic lookup. The bind stores what the prefix's declaration stored: a
`Proxy` fetched, a container read through, the value itemized as a `$` store
is. It also marks each name readonly, as the prefix did. A short last batch
still raises "Too few positionals passed" as the body's error, after the full
batches ran. `EVAL` and `CALLER::` still see the parameters: the bind mirrors
them into the env while such a run-time lookup is possible.

`for $l.list -> $i, $t { }` over 18 elements went from 36.4µs to 11.0µs per
call, and the Trie-creation-native benchmark's per-word `word-array`, which
loops `for $word.list.kv -> $i, $token`, from 121µs to 74µs.
