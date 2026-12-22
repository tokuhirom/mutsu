---
type: perf
---
A `.map` over a WhateverCode no longer installs the closure's `WhateverCode` marker in the consuming frame and puts it back for every pull: the marker is the closure's identity, read from its own env, and the body never reads it. A body that reads its topic only from its slot and captures nothing (`@a.map(* ~ "x")`) now skips the save and restore of the consuming frame's bindings altogether. `@a.map(* ~ "x").join` over two elements costs 26.2k instructions instead of 27.7k, `@a.map(*.WHICH).join` 37.5k instead of 38.3k (#22833).
