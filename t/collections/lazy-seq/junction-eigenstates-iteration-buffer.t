use v6;
use Test;
use nqp;

# BDD::Behave's diff of a junction counts and reads the eigenstates with
# positional nqp:: ops.

plan 8;

my $j = any(1, 2, "x");
my $e := nqp::getattr(nqp::decont($j), Junction, '$!eigenstates');
is $e.^name, 'IterationBuffer', 'the eigenstates are an IterationBuffer';
is nqp::elems($e), 3, 'nqp::elems counts them';
is nqp::atpos($e, 2), 'x', 'nqp::atpos reads one';
ok nqp::existspos($e, 2), 'nqp::existspos finds the last one';
nok nqp::existspos($e, 3), '... and nothing after it';
is $e.List, (1, 2, 'x'), '.List';
my $n = 0;
$n++ for ^nqp::elems($e);
is $n, 3, 'a loop over the count';

my role R { }
my $m = all(4, 5) but R;
is nqp::elems(nqp::getattr(nqp::decont($m), Junction, '$!eigenstates')), 2,
    'through a mixin';
