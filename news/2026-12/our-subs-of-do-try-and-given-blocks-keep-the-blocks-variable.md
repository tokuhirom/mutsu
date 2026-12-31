# An `our sub` in a `do`, `try` or `given` block of a module keeps the block's variable

Since #25846, a closure or a `start` block in such a sub assigned to the
file's variable of the same name:

```raku
my $z = 100;
module A { do { my $z = 11; our sub f { (-> { $z = 9 })(); $z } } }
say A::f();  # 9, was 11
say $z;      # 100, was 9
```

The sub now takes the block's variables along in hidden slots, as a sub in a
plain `{ }` block of a module does. `.push`, `+=`, `:=` and `EVAL` in the sub
find the right variable too, and so do `state` variables of a `do` or `given`
block.
