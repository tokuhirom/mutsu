# A closure cannot assign to the read-only parameter of its pointy block

In `-> $v { my $x = f({ $v = 1 }) }` the inner closure changed `$v` without an
error. It dies again with "Cannot assign to a readonly variable or a value", as
do `$v++`, `$v += 2` and `$v .= succ` there.
