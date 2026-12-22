# A `FIRST` phaser as a block's last statement gives the block its value

A `FIRST` phaser written as the last statement of a block now gives the
block its value on every pass, as Rakudo does: `(^3).map({ FIRST ++$i })` is
`(1 1 1)` and `sub f { FIRST ++$i }` returns the same value on every call.
The phaser still runs before the rest of the body. Also, `(FIRST say 1)`
is `True`, the value of its statement (#23004).
