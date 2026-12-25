# A typed scalar refuses the array or hash of another variable

`my $v = [3]; my Int $n; $n = $v` left the array in `$n`. It is an
`X::TypeCheck::Assignment` now, as for `my Int $n = $v`. The same goes for
`$n = @a`, `$n = %h`, typed attributes and typed `is copy` parameters. A
coercion type such as `Int()` converts the value.
