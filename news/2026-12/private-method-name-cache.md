# A private method call no longer builds its name per call

`self!helper(...)` (and a `.^meta` call) named its dispatch target by
`format!`-ing the `!`/`^` prefix onto the method name and interning the result
on every call. The prefixed symbol is now built once per (modifier, name) and
kept in a thread-local map; both method-call opcodes read it from there.

A loop of 20 000 public calls that each make one private call went from
415.2M to 406.1M instructions (~450 per call). This is part of the
per-call overhead in `LeftistHeap`'s merge recursion, which the
Grid-graph-shortest-path benchmark (#21074) exercises.
