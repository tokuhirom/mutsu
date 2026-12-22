# A `FIRST` phaser used as a term keeps its value

A `FIRST` phaser used as a term now yields its value on every pass, as
Rakudo's does: `for 1, 2 { @r.push: (FIRST { 1 }) }` gives `[1 1]`, and
`say (FIRST my $x = 5)` prints `5`. Before, the term was empty. Inside an
`if` block in a loop it runs again on each entry of the block. Also, a
parenthesized `state` initializer in a routine
(`sub f { (state $x = ++$i) }`) no longer runs again on every call (#22971).
