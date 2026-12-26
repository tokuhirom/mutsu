# A sub called ahead of a `my` statement shares the scope's variable

In a `do` block, a sub that ran before the declaration of a variable it uses
got a new variable on each call:

```raku
say do { my @r = (^3).map({ f() }); my $v = 30; sub f { $v++ }; @r };
# [0 1 2]; was [0 0 0]
```

A sub in a block of an `EVAL` now finds the block's variables also when a
routine runs the closure that calls `EVAL`, and a routine of a module finds the
types of a `my module` beside it when it is called from outside.
