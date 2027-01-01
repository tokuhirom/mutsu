### Code in a regex uses the variable of the method around it

`class C { my $n = 1; method f { my $n = 2; "x" ~~ m/x { $n = 3 }/; say $n } }`
changed the class's `$n`. Code in `m/…/`, in a `my token` and in a `my regex`
now uses the nearest variable of the name, as it did in `/…/`. An assignment by
`EVAL` beside an `our` variable of the class does too.
