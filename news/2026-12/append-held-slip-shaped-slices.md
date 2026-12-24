# Slices of a shaped hash, and `append` of a Slip in a variable

`%h{"a","b";1} = 5,6` on a `my %h{Str;Int}` stores under the key lists
`("a", 1)` and `("b", 1)`. It made nested hashes that no subscript could read. Slices read them back: `%h{"a","b";1}`, `%h{*;1}`.

`@a.append($s)` with a Slip held in `$s` adds it as one element, as Rakudo
does. Beside other arguments (`@a.append($s, 3)`) it gives its elements.
`FatRat.Real` is a `FatRat` (#23516).
