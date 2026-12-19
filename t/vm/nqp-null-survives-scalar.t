use Test;
use nqp;

# NQP's null stays null through a scalar assignment (#22809). Each
# expectation is rakudo 2026.11's.

plan 7;

my $t = nqp::atkey(nqp::hash(), "x");
is nqp::isnull(nqp::decont($t)), 1, 'a missing atkey stored in a scalar is still null';
is nqp::isnull(nqp::atkey(nqp::hash(), "x")), 1, 'a missing atkey is null';
is nqp::isnull(nqp::atkey(nqp::hash("x", 1), "x")), 0, 'a present key is not';

my $u = nqp::null;
is nqp::isnull(nqp::decont($u)), 1, '`nqp::null` stored in a scalar is still null';
is nqp::ifnull(nqp::null, 3), 3, '`nqp::ifnull` takes the fallback';
is nqp::defined(nqp::null), 0, 'null is not defined';
is nqp::eqaddr(nqp::null, nqp::null), 1, 'null is one value';
