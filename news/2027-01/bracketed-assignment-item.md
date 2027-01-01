# `[+]=`, `mod=` and `(|)=` assign one item, also in an argument without parentheses

`f $v [+]= 3` was read as `(f $v) [+]= 3`, and `$v [+]= 3, 4` and `$v foo= 3, 4`
took the whole list. Both now read as `$v += 3, 4` does: the assignment ends at
the comma and is an argument of `f`.

`$code(1) [+]= 3`, `$code(1) mod= 3` and `temp $code(1) = 3` are no longer syntax
errors, and `f(1) mod= 3`, `$o.m(1) [R-]= 3` and the like call the routine once
instead of twice.
