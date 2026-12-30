# `$w ~ $.x` sees what the call to `x` writes to `$w`

`$.x`, `@.x` and `%.x` are method calls on `self`, but the compiler took them
for plain variable reads when it asked whether a later operand or argument can
change an earlier one. `$w ~ $.x`, `$w + $.x`, `f($w, $.x)` and
`$o.m($w, $.x)` therefore used the value `$w` had before the call, unlike
`$w ~ self.x`. They now agree with Rakudo.
