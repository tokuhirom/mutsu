# `state` variables in the blocks of phasers

- `for 1..3 { ENTER { state $n = 10; say $n++ } }` prints 10, 11 and 12: the
  `state` variables, `$` and `once` of an `ENTER` block never start afresh.
- Those of a loop's `NEXT` block start afresh once for each run of the loop, and
  an iteration ended by `next` shares them with one that ran to its end.
- Those of `LEAVE`, `KEEP`, `UNDO`, `PRE` and `POST` start afresh each time the
  phaser runs.
- A variable declared in an `ENTER` block no longer hides one of the same name
  around the phaser: `my $n = 1; sub f { ENTER { my $n = 10 }; $n }` answers 1.
