# Regex adverbs read their number and their negation

`"ABC".match(/:i(1) abc/)` took `(1)` as a capture group and did not match, and
`m:1i/abc/` died with an internal error. `m:0i/abc/`, `m:0g/a/`, `m:!g/a/` and
`s:0i/abc/z/` now switch the adverb off, and the last spelling of an adverb wins
(`m:i:!i/abc/`). As in Rakudo, `m:i(1)/abc/` is refused: the value of such an
adverb "must be known at compile time".
