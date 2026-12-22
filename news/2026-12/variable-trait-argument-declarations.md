# A variable declared in a variable trait's argument is an ordinary declaration

`my @c is probe(my $r)` declares `$r` in the scope of `@c`, before it. A use of
`$r` ahead of the statement is now rejected at compile time, as Rakudo does.
Inside a block, routine, class or loop body, a value the trait handler writes
through the argument now reaches `$r`; before, it was lost there (#22508).
