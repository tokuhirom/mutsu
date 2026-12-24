# `$s = 1 ... 5` assigns 1, and `1 => 2 and 3` is not a pair of 3

- `...`, `...^`, `^...` and `minmax` are looser than item assignment:
  `my $s = 1 ... 5` sets `$s` to 1, as `$s += 1 ... 5` and `has $.x = 1 ... 5`
  do. Write `my $s = (1 ... 5)` for the sequence. Array variables still take all
  of it (#23654).
- The loose word-logicals are looser than `=>`: `$x = 1 => 2 and 3` assigned
  `1 => 3` (#23521).
- An infix declared `is tighter(&infix:<*>)` is looser than a prefix `-`, `!` or
  `?`, so `-2 op 3` is `(-2) op 3` (#23521).
- A sequence of four or more seeds without a pattern in the last three
  (`1, 2, 4, 7 ... 3`) dies with `X::Sequence::Deduction`, and a string counts
  towards a number: `"5" ... 3` is `5, 4, 3` (#23507).
- Ranges compare by the kind of their first endpoint, and a type object is
  inside `-Inf .. Inf` (#23507).
- `/a%no/`, `/%$x/` and `/<%h>/` report the same mistakes as in Rakudo (#23645).
