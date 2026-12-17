# A `my` in a variable trait argument stays declared after an anonymous one

`my @b is probe(my $); my @c is probe(my $r); say $r` died with "Variable '$r'
is not declared". The unit's undeclared-variable check walked a declaration's
lifted trait application (the `BEGIN` that `lift_unit_var_traits` builds) as a
scope of its own, so the `my $r` written in the trait argument was not seen in
the declaration's scope. It passed only when a parse-time run of the trait had
already left `$r` in the environment, which an earlier anonymous `my $` or
`my @` argument prevented. The check now reads a lifted trait application's
arguments in the scope of the declaration that carries the trait, as rakudo
does (#22490).
