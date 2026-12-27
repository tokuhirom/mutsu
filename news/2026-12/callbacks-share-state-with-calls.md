# `.map` and a direct call share a block's `state`

- `my $c = { state $n = 0; say ++$n }; $c(1); (1,2).map($c).sink; $c(1)` prints
  1 to 4. The block that `.map`, `.grep` or `.first` ran had `state` variables
  of its own, so the count started over in each.
- `(1,2,3).map({ state $n = 0; LEAVE { }; ++$n })` answers `(1 2 3)`: `state` in
  a block with a `LEAVE`, `KEEP` or `UNDO`, or with a `my class` or `my enum`,
  started afresh with each element, or lost its value after the first.
