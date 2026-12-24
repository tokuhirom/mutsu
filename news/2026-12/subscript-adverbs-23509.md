# Subscript adverbs resolve every index first

`@a[1..*]:!exists` stops at the end of the array; it used to answer for a million
indices. In `@a[0, *-1, *]:exists` each of `*-1` and `*` is counted out, `*` as a
list of its own, and a lazy index list stops at the first missing element. With
`:delete`, an index named twice finds nothing the second time.

`@a[$i++]:delete:exists` evaluated the index twice, and so deleted another
element than the one it answered for. `:exists:k` and `:exists:v` throw
`X::Adverb`.
