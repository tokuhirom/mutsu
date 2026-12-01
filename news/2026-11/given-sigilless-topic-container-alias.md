`given` now binds `$_` to the writable container of a sigilless
lexical topic, including a `\x` parameter. Assignments and calls that relay
`$_` update the original variable. A sigilless binding to an immutable value
remains read-only.
