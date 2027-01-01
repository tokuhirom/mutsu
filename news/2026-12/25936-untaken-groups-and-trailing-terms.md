# Groups of a branch that was not taken, and the last term of a `rule`

A sub-match listed the groups of a branch that was not taken: with
`token TOP { (x) | b }`, `G.parse("b").list` was `(Mu,)`. It is `()` now, as it
already was for a match made with `~~`.

`rule { a? }` failed on `"ab"`. In a rule, a term that whitespace follows can
give its match back when the implicit `<.ws>` fails, and mutsu did not do so
for the last term, nor for a separated list there (`rule { a+ % " " }`). The
rule matches the empty string there now, as in Rakudo.
