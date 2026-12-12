# A `grep` block returning a Regex matches it against the element

Under `use v6.c`, `("ab", "c").grep({ /b/ })` kept every element, and
`.grep(-> $x { /b/ })` got the answer from the outer `$_` under every
language version. mutsu boolified the returned Regex against whatever `$_`
the block had captured, and under `v6.c` that topic was not captured at all.
Rakudo's `grep` matches a Regex result against the element itself
(`$result.ACCEPTS($value)`). The grep loops now do the same through
`grep_predicate_verdict`, so both forms give `(ab)`. `first` and other
predicate takers still boolify a Regex result, as rakudo does. US-ASCII's
"CRLF using role" test relies on this (#21431).
