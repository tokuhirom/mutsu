# `ENTER` in an `EVAL` and a `gather` runs first

`EVAL 'say 1; my $x = ENTER { say 2; 3 }; say $x'` prints `2`, `1`, `3`, and
`gather { take "b"; ENTER take "e" }` gives `e`, `b`, as in Rakudo. The phaser
ran where it was written, and an `ENTER` that ended an `EVAL` gave it no value.
