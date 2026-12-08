use Test;

plan 6;

my %same = :caller(1);

sub rejected-local-store() {
    my %same = :x(:y(1));
    throws-like { %same<x><y> = 2 }, X::Assignment::RO,
        'a refused two-level store raises through a local slot';
    is-deeply %same, {:x(:y(1))},
        'the refused two-level store leaves the local intact';
    dies-ok { %same<x><y><z> = 2 },
        'a refused deep store raises through a local slot';
    is-deeply %same, {:x(:y(1))},
        'the refused deep store leaves the local intact';
}

rejected-local-store();
is-deeply %same, {:caller(1)},
    'the caller binding with the same name remains intact';

our %named = :x(:y(1));
throws-like { %named<x><y> = 2 }, X::Assignment::RO,
    'a refused named store still restores its target';
