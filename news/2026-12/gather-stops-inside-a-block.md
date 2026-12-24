# A lazy `gather` goes on inside the block where it stopped

A `gather` read one element at a time stops at each `take`. When that `take`
was in a nested bare block or an `if` branch, the block's scope was closed at
the stop, so its variables were empty when the body went on, its `LEAVE` ran
early, and a branch could start over and take the same element twice:

```raku
my $g := gather { for ^2 { { my $y = 5; take $y; take $y + 1 } } }
say $g[0], $g[1];   # was 51, now 56
```

`BlockScope` and `BlockLocalScope` now park where they stopped, as `try` and
`do` blocks already did, and give their variables back when the next element is
asked for (#23440).
