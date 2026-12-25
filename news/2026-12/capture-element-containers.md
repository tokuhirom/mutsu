# A Capture holds the containers of what it captures

`\(@a[0])`, `\(%h<k>)`, `\(|@a)` and `\(|%h)` used to copy the elements they
captured. They now hold the elements' containers, as `\($x)` already held the
variable's, so a store through the Capture reaches the array or the hash. A
missing element is created by the first store.

A store also reaches a Capture that is itself an element or the answer of a
method: `@l[0][0] = 7`, `%h<a>[0]++`, `$p.value[0] = 7`, `my $y := @l[0][0]`.
These died with "Cannot modify an immutable Capture", or replaced the Capture
with a new array.

`\("a" => 1)` renders its positional Pair as `"a" => 1` also when the Pair was
captured from a container.

A sub declared in a block now binds an element argument's container, as a sub
of the unit does: `my $r = do { sub f($c is rw) { $c = 7 }; f(@a[0]) }` died
with "expects a writable container".
