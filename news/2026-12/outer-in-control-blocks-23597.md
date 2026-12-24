# `$OUTER::x` counts written blocks in every control form

`OUTER::` steps over one block per block that is written. In several forms
mutsu counted a scope of its own, or lost one: the body of `if`, `elsif`,
`with` and `while` with a parameter, `do if`, a block with a `CATCH` or a
`LEAVE`, and `react`.

    my $d = 1;
    { my $d = 2; if 1 -> $x { my $d = 3; say $OUTER::d, $OUTER::OUTER::d } }  # 21

Leaving a block also restored the value of a shadowed variable into every
variable of that name, so the second `$OUTER::OUTER::d` of one block could read
the wrong one. It restores only the variable the name denotes there.

A pointy block under a statement modifier runs with the tested value:
`-> $x { say $x } if 3` prints `3`; before, the block was never called.
(#23597)
