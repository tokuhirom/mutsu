# A `multi` named like a core routine no longer hides the core candidates

`multi pick(Str:D $a) { ... }` made `pick(1, 5)` a compile-time error, and so
did `roll`, `set`, `bag`, `mix`, `list`, `slip`, `hash`, `chrs`, `split`,
`index`, `rindex` and `samecase` (#23070). The core candidates now stay
reachable for every core routine. With such a `multi reduce`, `map`, `grep` or
`sort` in scope, passing an operator (`reduce(&infix:<+>, 1, 2)`) works too.
A `+values` or `+@values` parameter now renders with its `+` in
`.signature.gist` and `.raku`.
