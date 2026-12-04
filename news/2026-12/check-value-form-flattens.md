# A value-form CHECK or INIT yields its list, not an item

`my @a = CHECK (1,2,3)` gave `[(1, 2, 3),]`: the array got one element, the
list itemized. rakudo gives `[1, 2, 3]`, as it does for `BEGIN` (#20216).

The phaser reordering lifts a value-form `CHECK` or `INIT` into a temporary
(`my $tmp; $tmp = do { ... }`) that runs at its phase, and it read the value
back through that temporary's Scalar. It now reads it decontainerized, so the
value is what the phaser's body produced. A list flattens into an array it is
assigned to, and a scalar still gets it itemized.
