# Binding `$_` in a block no longer makes the outer `$_` read-only

`sub b($y) { { $_ := $y }; $_ = 3 }` died with "Cannot assign to a readonly
variable or a value": the read-only mark of the block's own topic outlived the
block (#23694).
