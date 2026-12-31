# Values with something mixed in step, format and match as in Rakudo

With `role Q { }`, `(2.5 but Q)++` and `('a' but Q)++` keep the role,
`('a' but Q) .. 'd'` no longer dies, and `('a' but Q) ... 'd'` ends. `.fmt` of a
list, a hash or a Pair formats what it holds, whatever `Str` was mixed into it.
A regex and `tr///` read the characters of a string itself, `.indent(2)` adds to
the string mixed in, and `(<3> but 'al').gist` is `3`. A type object with a
string mixed in (`Int but 'in'`) refuses `substr` and its kin (#25784).

A list, a hash, a set or a Pair is searched by what it holds, `.grep` and
`.first` read the string mixed into an element, and a Range ends at the string
mixed into its last value.
