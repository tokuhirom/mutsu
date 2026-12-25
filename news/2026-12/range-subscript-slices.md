# Slices of a `Range`, `.end` of a `Range`, and negative positions in a slice

`(1..3)[*]` was `Nil`, a computed, fractional or string position inside a list
of positions (`(1..5)[0, *-1]`) read `Nil`, a range among the positions was
dropped, and a range of positions stopped at the end instead of answering
`Nil` for the places past it. `(2..5).end` was always 0.

A position before the first element inside a slice (`@a[$i, 0]` with `$i` at
-1, `@a[*-5..*-1]` of three elements) read `Any` or `Nil`, or was dropped. It is
`X::OutOfRange`, as the single `@a[$i]` already was.

A bare `*` beside a `WhateverCode` in a range is its open end: `(*-1..*)(5)`
is `4..Inf`, and `(*-3..*-1)` takes two arguments.
