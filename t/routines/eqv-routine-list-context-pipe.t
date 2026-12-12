use Test;

# A list-context pipe (`@$supply`, `$supply.list`) passed to a built-in
# routine stays a List, so `&infix:<eqv>` answers like the operator form.
# From Supply::Folds, whose test runs `cmp-ok @(SUPPLY), &[eqv], (...)`.

plan 5;

my $s = supply { emit 1; emit 2 };
ok &[eqv](@$s, (1, 2)), '&[eqv] on @$supply against a List';
ok &[eqv]($s.list, (1, 2)), '&[eqv] on $supply.list against a List';
ok (@$s eqv (1, 2)), 'the operator form agrees';
nok &[eqv]((1, 2).map(* + 0), (1, 2)), 'a Seq pipe is still not eqv a List';
cmp-ok @(supply { emit 3; emit 4 }), &[eqv], (3, 4), 'cmp-ok with &[eqv]';
