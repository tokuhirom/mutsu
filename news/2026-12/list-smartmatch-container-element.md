# List smartmatch reads a variable element's value

In a list smartmatch, a right-hand element written as a variable (`$`, `$x`)
now matches with the value it holds, as a top-level `$v ~~ $x` does.
`(1, True) ~~ ($, Bool)` and `(1,) ~~ ($type,)` answered False.

Hyperscript's `given $pair.key, $pair.value { when $, Bool { ... } }` now
renders a boolean attribute like raku (#21110).
