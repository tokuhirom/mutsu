# A `my token` no longer makes an inner block erase an outer variable

After `my $b = "x"; my token t { a $b }; { my $b = "y" }` the outer `$b` was
`Nil`: the token closed over every `$b` of the routine, that of the block
included. It now closes over the one in scope where it is declared (#25575).
