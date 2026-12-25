# A wrapped regex runs its wrappers when a pattern interpolates it

`&g.wrap(...)` worked for `$str ~~ &g`, `.match(&g)`, the string methods and the call `<g>`. A pattern that
got the regex in another way went to its source directly (#24271):

- `<$q>`, `$q`, `<&h>`, `$(&g)`, `<{ &g }>` and an element of `@a` run the wrappers at each position the
  regex is tried at. `$(&g)` of a regex without a wrapper matched nothing; it matches as the regex now.
- A code block of a wrapped pattern ran twice for the first match of `.subst`, `.comb`, `.split`,
  `.contains` and `.match` with adverbs. It runs once.
- An `INIT` or a `CHECK` phaser sees the named regexes of its scope: `my regex e { D }; INIT { say &e.raku }`
  printed `Nil`.
- `&foo` ahead of `my regex foo {...}` is the regex, as `&f` ahead of `my sub f` is the sub; it was `Nil`
  (#24290).
