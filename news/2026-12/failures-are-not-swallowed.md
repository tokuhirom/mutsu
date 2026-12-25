# An unhandled `Failure` is no longer read as a value

An operator or a built-in method that reads the value of an unhandled `Failure`
throws its exception, as in Rakudo. mutsu used to answer something, so the error
was lost: `1 .. $failure` was a range, `"abc".substr($failure)` was `abc`,
`$failure cmp 1` was `More`, `(1,2).head($failure)` said that a `List` has no
method `head`, and `(^5)[$failure .. 3]` crashed (#24096).
