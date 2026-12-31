# Binding a new variable to a parameter, an array or a hash is faster

`my $z := $p` where `$p` is a parameter, `my @b := @a` and `my %g := %h` no longer look either name up when only the routine itself uses the two variables.
