# `Seq.rotate(0)` leaves the `Seq` alone, `index` takes any list of needles

Two behaviours follow Rakudo 2026.12 (#23477). `Seq.rotate(0)` returns the
`Seq` itself without consuming it. `index` and `rindex` bind their arguments
the way Rakudo's candidates do: any `Positional` (a `Seq`, a `Range`) is a list
of needles, an out-of-range position fails with "Position in calling 'index'
out of range. Is: -1, should be in 0..3", and a position that is not a number
dies instead of counting as 0.

`rotate($seq, $n)` called as a sub also works; it answered `Nil`.
