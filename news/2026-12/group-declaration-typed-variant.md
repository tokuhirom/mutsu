# A list of plain declarations lowers to a typed `Stmt::GroupDecl`

ADR-21128 slice 5. `my ($a, @b);` used to lower to a plain `SyntheticBlock` of declarations. So
did `my $a = 1, my $b = 2` and `(my $y = 2, my $z = 3)[1] = 99`. Consumers found them with
`is_group_declaration`, which matched any block made only of declarations. The BEGIN-prologue
partition, the package-body split, the expression-position compiler arm and the `Z`/`X` operand
each called it.

The three forms now lower to `Stmt::GroupDecl`, built only by
`ast::signature_decl::group_declaration`. The consumers read it through
`signature_decl::declared_one_by_one`. That reader also returns the declaration that a sigilless
or typed `.=` declaration wraps. Those wrappers have no typed variant yet. The
`synthetic-block-consumers` ratchet drops from 50 to 40.
