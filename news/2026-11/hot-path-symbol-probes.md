# Hot-path name probes read pre-interned symbols

Several per-call paths in grammar-action code asked their questions by
name, and each by-name probe is a thread-local string-hash lookup of roughly
130 instructions:

- prefix `~` (`~$match`, once per capture in action code) asked the full
  `prefix:<~>` resolver by name, then probed `Stringy` and `Str` on the
  cursor's class by text. It now asks the resolver's negative gate by the
  pre-interned `prefix:<~>` symbol first, and probes the cursor class (already
  a symbol on the lazy Match) with `has_user_method_of`;
- `make` and `$<key>` found the frame's `$/` slot by text and read the env
  by text; they now use the well-known `$/` symbol and the constant's
  interned symbol;
- a `<subrule>` call's runtime-parameter memo re-interned the rule name the
  call spec already holds interned.

On the YAMLish `load-yaml` workload of #19644 (callgrind, 13 iterations minus
3, per iteration, precompilation cache warm on both sides) this removes a third
of the string interns and lookups (25.8k to 17.1k), cuts instructions by 2.3%
(96.3M to 94.1M) and L1i misses by 1.6% (5.33M to 5.25M). `method-call` is
unchanged.
