# `my method` is visible only in its scope

A `my method f` or `my submethod f` declared in a routine or a block stayed
visible to the whole program after that scope had ended, and one declared in a
block could not hide a sub of the same name. It is now scoped as a `my sub` is:

```raku
sub make() { my method f() { self + 1 }; &f }
say make()(3);    # 4
f(1);             # Undeclared routine: f
```

The `my method`s of a class body are no longer callable outside the class
either, a call may come ahead of the declaration, and `self` works beside a
named invocant (`my method f($s: $x) { self }`) in a class body too (#24973).
