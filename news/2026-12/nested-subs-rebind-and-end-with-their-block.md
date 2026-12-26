# A nested sub rebinds its block's variable, and ends with its block

`my Int $v = 1; my sub b { $v := 5 }; b(); $v` now gives 5: a sub that rebinds a
typed variable of the block it is declared in left the block with the old
binding. A closure made before such a sub sees the new binding too (#24390).

A sub declared in a block that a routine runs (`subtest { my $v; my sub b { $v } }`)
reads the block's own `$v`, not a caller's variable of the same name.

A `sub` declared in the body of a `while`, `loop` or `repeat`, or in an `if` branch
used for its value, ends with that block. It stayed visible afterwards, and could
answer for an outer sub of the same name.

A `gather` that writes a captured `$n` no longer changes the `$n` of the routine
that pulls it (#24395).
