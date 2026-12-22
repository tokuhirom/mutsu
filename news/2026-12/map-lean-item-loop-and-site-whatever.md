# A small `.map` over a WhateverCode costs less to set up

`@a.map(* ~ "x").join` on a two-element array paid about 17k instructions of `.map` overhead
around the two body runs. Two parts of that are gone (ADR-22833 Amendment 2):

- A callback that touches no environment binding (it reads its topic from its slot, captures
  nothing, has no phasers) now runs a lean per-item loop inside the same pull. The loop skips the
  per-item frame bookkeeping, write-back closure and readonly scope that such a body cannot
  observe, and settles `next`, `last`, `when` and errors through the same code as the general
  loop.
- A capture-free WhateverCode passed straight to a built-in `.map`, `.grep` or `.first` on an
  `Array`, `List`, `Seq` or `Range` is built once per site and reused, instead of being built and
  dropped on every evaluation. A user class with its own `map`, a wrapped or overridden built-in
  method, or a user `^find_method` still gets a fresh closure each time.
  `MUTSU_MAP_PLAN_SHARE=off` turns the reuse off.

`@a.map(* ~ "x").join`: 27.6k -> 24.2k instructions per iteration; `@a.map(*.WHICH).join`:
38.3k -> 35.7k. Wall time of the map overhead on the first shape: 3.2 us -> 2.4 us.
