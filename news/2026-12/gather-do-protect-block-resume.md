# A lazy `gather` no longer loses elements in a `do` or `protect` block

```raku
my @h := (gather { for 1..3 -> $i { do { my $k = $i; take $k; take $k * 10 } } }).cache;
say @h[0];  # 1
say @h;     # (1 10 2 20 3 30), was (1 0 2 20 3 30) with a warning
```

Asking a lazy `gather` for one element stops its body at a `take`. When that
`take` sat in a `do` block with a declaration of its own, or in a `{ ... }`
inside a string, the block's variables were gone when the body went on, and the
rest of the block was skipped. The block now gets its variables back and
continues after the `take`.

In a block given to `Lock.protect` the rest of the block was skipped as well.
Such a block now runs to its end before the `gather` stops, so the lock is
never left in the middle of its critical section.
