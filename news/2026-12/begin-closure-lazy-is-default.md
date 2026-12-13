# A scalar with `is default` reached by a BEGIN closure takes its value lazily

A scalar declared with a literal `is default(...)` that a closure made in a
nested `BEGIN` writes now behaves like a plain one (ADR-21236): it takes the
closure's write when its scope first touches it, and after that first touch
the scope's own container no longer sees the closure's writes. So
`my $w is default(3); BEGIN { $c = { $w = 5 } }; say $w; $c(); say $w` prints
`3` twice, as rakudo does, instead of `3` then `5`. The default still applies.
