# `EVAL` code may name a type like a variable around it

`my $Kind = 3; EVAL 'my class Kind { }; $Kind'` is `3`. Before, the code of the
`EVAL` read the type through `$Kind`, and an assignment to `$Kind` there did not
reach the variable outside (#25784).

`::('Kind')` finds a type beside a `$Kind`, where it answered a Failure.
