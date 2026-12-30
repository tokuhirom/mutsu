# Built-in operations call an object's own `Str`, `Numeric` and others faster

`~$o`, `"$o"`, `$o eq 'x'`, `$o + 1` and a list joining its elements call a
method of the object's class. These calls now reuse the decision an ordinary
`$o.Str` call makes once per class, instead of looking the method up again each
time.

The body of a `proto method Str` or `proto method Bool` now runs for `~$o` and
`$o ?? … !! …` as well; it was skipped.
