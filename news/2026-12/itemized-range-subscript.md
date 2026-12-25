# A Range in a `$` variable is one subscript everywhere

With `my $r = 1..3`, `@a[$r]:kv`, `@a[$r]:p` and `@a[$r]++` address `@a[3]`, as
`@a[$r]` already did. A Range without an end dies with "Cannot convert Inf to
Int" instead of answering `(Any)`.
