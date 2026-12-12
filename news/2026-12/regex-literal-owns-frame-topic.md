# A regex result is boolified against the right `$_`

A regex value boolifies by matching the `$_` of the scope its literal was
written in. mutsu decided whether a frame uses `$_` by looking for the name
`_` in its constants, and a frame whose only use of the topic is a regex
literal (`sub f { /x/ }`, `{ /a/ }`) names none. So a routine got no fresh
`$_` of its own, and its regex matched the caller's topic from the second call
on; a block did not share its creator's topic container, so `$_ = 'c'; my $r =
{ /a/ }; $_ = 'a'; ?$r()` answered `False` where rakudo answers `True` (#21463).
A `LoadRegexClosure` that captures the topic now marks the frame as reading it.

Under `use v6.c` a regex literal captures no `$_`, and boolifying it matches
the `$_` of the code doing the boolifying. Inside `first` that is the element
being tested, so `<c ab>.first(-> $x { /b/ })` is now `ab` there, as on
rakudo, where mutsu took the regex value itself as true and answered `c`.

`Regex.Bool`, `.so` and `.not` now answer `False` silently on an undefined
topic, as `?$re` already did and as rakudo does, instead of warning about an
uninitialized value.
