# Each clone of a block has its own `ff` and `fff` state

A flip-flop kept its on/off state per place in the source. A closure or
routine that ended while the operator was on left it on for the next call:

```raku
sub evens(@a) { @a.grep({ $_ == 1 ff $_ == 3 }).List }
say evens((0, 1, 2));          # (1 2)
say evens((0, 1, 2, 3, 0));    # was (0 1 2 3), is (1 2 3)
```

The state is now a `state` variable of the block, so each closure and each
routine call starts switched off, as in Rakudo. A flip-flop used as the pattern
of a smartmatch (`$_ ~~ (1 ff 3)`) also works for numbers now.
