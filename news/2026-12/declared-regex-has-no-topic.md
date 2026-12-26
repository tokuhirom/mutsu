# `token { a }` no longer matches `$_` by itself

A regex declared with `token`, `regex` or `rule` has no topic, so it is always
`False` as a condition. mutsu matched it against `$_`, as it does for a literal
`/a/`; a `token { a }` standing alone as a statement even set `$/`, and warned
about an undefined `$_`.
