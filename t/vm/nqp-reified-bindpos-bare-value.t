use Test;
use nqp;

# #20116: a bare value `nqp::bindpos` binds into an Array's `$!reified`
# (an IterationBuffer) has no container, so `nqp::atpos` reads it back as the
# value, not as a Scalar. Hash2Class's lazy List objectifies a slot exactly
# once by asking `nqp::iscont` of it. Checked against rakudo.

plan 8;

my @a = 1, 2;
my $r := nqp::getattr(@a, List, '$!reified');
ok nqp::iscont(nqp::atpos($r, 0)), 'an assigned Array slot reads as a container';
nqp::bindpos($r, 0, "obj");
nok nqp::iscont(nqp::atpos($r, 0)), 'a slot bound to a bare value reads as no container';
is nqp::atpos($r, 0), 'obj', '... and reads as the bound value';
is @a[0], 'obj', 'the Array sees the bound value';
throws-like { @a[0] = 3 }, Exception, 'the bound slot is not assignable';

my $v = 3;
nqp::bindpos($r, 1, $v);
ok nqp::iscont(nqp::atpos($r, 1)), 'a slot bound to a container reads as that container';

my class Objectified is List {
    method new(\array) {
        nqp::p6bindattrinvres(nqp::create(self), List, '$!reified',
          nqp::getattr(nqp::decont(array), List, '$!reified'))
    }
    method AT-POS(int $pos) {
        nqp::iscont(my $value := nqp::atpos(nqp::getattr(self, List, '$!reified'), $pos))
          ?? nqp::bindpos(nqp::getattr(self, List, '$!reified'), $pos, $value<n> * 10)
          !! $value
    }
}
my $o = Objectified.new([{ n => 1 }, { n => 2 }]);
is $o[0], 10, 'the first read objectifies the slot';
is $o[0], 10, 'a second read sees the bound value, not a container';
