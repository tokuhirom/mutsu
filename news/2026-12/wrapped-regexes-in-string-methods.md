# A wrapped regex runs its wrappers in the string methods and when interpolated

`&g.wrap(...)` of a named regex worked for `$str ~~ &g`, `$str.match(&g)` and the call `<g>`. The other
ways to use the regex went to its pattern directly (#24271):

- `.subst`, `.comb`, `.split`, `.contains`, `.trans` and `.match` with adverbs run the wrappers once per
  method call, with a cursor where the search starts, as in Rakudo. A wrapper that answers `Nil` or a
  failed cursor means that nothing matches.
- `<$q>`, `$q`, `<&h>`, `$(&g)`, `<{ &g }>` and an element of `@a` run them at each position the regex is
  tried at. `$(&g)` of a regex without a wrapper matched nothing; it matches as the regex now.
- An `INIT` or a `CHECK` phaser sees the named regexes of its scope: `my regex e { D }; INIT { say &e.raku }`
  printed `Nil`.
