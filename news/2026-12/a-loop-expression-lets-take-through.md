# A `take` in a loop used as an expression reaches the `gather` around it

`do while`, `do until`, `do loop` and `lazy for` collect the values of their
iterations. mutsu ran them as a hidden `gather`, and a `take` in the body went
into that one:

```raku
gather { my $i = 0; my @r = do while $i < 3 { take $i; $i++; $i * 10 }; take @r.raku }
# was  ("[0, 10, 1, 20, 2, 30]",)
# now  (0, 1, 2, "[10, 20, 30]")
```

The loop's values now go to a sequence of their own, which `take` passes by.
Without a `gather` around the loop, `take` is refused as anywhere else.

The value of a block's last statement was lost in several forms, and is now
what Rakudo gives:

- `do repeat { ... } while ...` collects its values.
- In these loops the last statement may be a declaration, an assignment, a
  block, a `sub`, or an output statement.
- A block that ends in `take $x` has the value `$x`, in every kind of block.
- `do for ... { say ... }` collects `True`.
- `.map({ for ... { } })` gives `Nil` for each item, not the item (#23967).
