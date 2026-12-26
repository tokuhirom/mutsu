# Objects of classes derived from built-in types work in more operators

An object of a class derived from `Int`, `Array`, `Hash`, `Str`, `Pair` or
`Date` now behaves as the value it holds in `1..$v`, `^$v`, `"a" x $v`,
`my @a[$v]`, `%h.push($v)`, `|$v`, hash keys and numeric comparisons, and a
list or hash with an `elems` of its own counts by it (#24784).

An object with a `Str` method is found by that string in `.contains`, `.split`,
`.subst`, `.trans` and the like when it is `Cool`, and in `/$obj/` always.
`warn $obj`, `die $obj` and a promise broken with an object use its `Str` for
the message. `.+` and `.*` no longer ask `FALLBACK` (#24785).
