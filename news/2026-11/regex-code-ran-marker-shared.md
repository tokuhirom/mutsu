# An inline regex code block's bookkeeping allocates less

Each run of an inline `{ ... }` block in a regex recorded that a block had
run by adding the engine's internal `CODE_RAN_VAR` marker to the capture
delta's regex-variable map -- a fresh map and a fresh key string per run --
and the next block then installed that marker into the env as if it were a
lexical, saved and restored it, and checked it for writes. The `make` slot was
read, cleared and restored through string-keyed env calls that re-interned
`"made"` each time.

A block that wrote no in-regex lexical now shares one prebuilt marker map
(a refcount bump), the marker is no longer installed as a lexical (no source
spelling can name it), and the `made` slot is addressed by a static symbol.

Per inline block (`{ make 1 }` in a grammar rule, callgrind, profiling
build): 27,335 -> 25,974 instructions. A warm YAMLish `load-yaml` of the
60-row bench document: 100.61M -> 100.38M. Refs #12917.
