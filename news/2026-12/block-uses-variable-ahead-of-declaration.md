# A nested block sees the variable its scope declares further on

`my $x = 1; { my $f = { $x }; my $x = 6; say $f() }` printed `1`: a closure or
a sub written ahead of a `my` found the outer variable of the same name. It is
now the scope's own variable from the start of the scope, as in rakudo, for
`$`, `@` and `%` variables, sigilless ones and literal constants. A `my \x` in a
condition or a statement modifier (`say x if my \x = 5`) is also the enclosing
scope's afterwards
([#24380](https://github.com/tokuhirom/mutsu/issues/24380)).
