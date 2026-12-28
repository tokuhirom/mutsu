# Uninitialized element warnings name the original variable

With `my $v`, the warnings from `($v, 1)[0] + 1`, `($v, 1).sort` and
`($v, 1).reduce(* + *)` now name `$v`. The name also survives positional
and named Capture lookups. An index counted from the end of an array
identifies a missing slot by its position, as in `@a[0]` (#23183).
