# A subscript assignment to an expression reaches a user postcircumfix

`A.new[4] = 1` went straight to `ASSIGN-POS`, skipping a user
`multi sub postcircumfix:<[ ]>(A:D \a, $pos, $v)` that `$a[4] = 1` already
called (#21814). Both store paths now try the user assignment form first,
for `[ ]` and `{ }` alike.
