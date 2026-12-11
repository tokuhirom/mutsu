# A subset's `where` exception propagates out of store-side type checks

#20982 let an exception thrown by a subset's `where` predicate escape
parameter binding, multi dispatch, smartmatch and scalar assignment. The
other type-check sites still read it as "does not match" and reported a type
check failure instead: rw attribute assignment, attribute initialization in
`.new` (scalar, array and hash attributes), typed array and hash element
stores, list and range assignment, `push`/`append`/`unshift`/`splice`,
element binding and increment, `Array[U].new`, and `--> U` return checks.

Those sites now check through `type_matches_value_checked`, as does the
per-loop memoized element check, so `my subset U where { die "u" }` dies with
`u` at each of them, as in rakudo (#20989).
