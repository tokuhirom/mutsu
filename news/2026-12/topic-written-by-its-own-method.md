# Methods that write the topic, and `.grep` on a hash

- `for %a, %b { .push("x", 9) }` and `.append("x", 9) for %h.values` write the
  hash. The pairs went into a copy when the topic lived in a local slot only.
- `.subst-mutate("a", "z") for @a` writes the elements, and the same call
  writes the variable under `given`, `with` and `for $s`.
- `$h.grep({ ... })` on a hash, a set or a single value runs its matcher when
  the answer is read, as `%h.grep` and `.map` do.
- The pairs of a `BagHash`, `MixHash` or `SetHash` write its weights when they
  come from `.list`, `.List`, `@$b`, `|$b`, `.map`, `.grep` or `for %b -> $p`,
  as those of `.pairs` do.
