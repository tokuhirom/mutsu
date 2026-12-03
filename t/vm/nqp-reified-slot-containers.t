use Test;
use nqp;

# #20121: a slot of an `IterationBuffer` reads as a container only where an
# Array's element Scalar lives there. A buffer `nqp::create` makes, a List's
# storage and an Array bound over a fresh buffer hold bare values, so
# `nqp::atpos` answers the value itself. Checked against rakudo.

plan 11;

sub cont(\v) is raw { nqp::iscont(v) ?? 1 !! 0 }
sub slot0(\list) is raw { nqp::atpos(nqp::getattr(nqp::decont(list), List, '$!reified'), 0) }

my $buffer := nqp::create(IterationBuffer);
nqp::push($buffer, 5);
is cont(nqp::atpos($buffer, 0)), 0, 'a value pushed into a fresh buffer is bare';
is nqp::atpos($buffer, 0), 5, '... and reads as itself';

is cont(slot0(List.new(1, 2))), 0, 'a List.new slot is bare';
my $mapped = (1, 2).map(* + 1).List;
$mapped.elems;
is cont(slot0($mapped)), 0, 'a .List slot is bare';

my @array = 1, 2;
is cont(slot0(@array)), 1, "an Array's slot is its element's Scalar";
my @pushed;
@pushed.push(3);
is cont(slot0(@pushed)), 1, '... after a push too';
is cont(slot0([1, 2])), 1, '... and for an array literal';

my ($x, $y) = 1, 2;
is cont(slot0(($x, $y))), 1, 'a List of containers holds those containers';

my $over-buffer := nqp::create(Array);
my $fresh := nqp::create(IterationBuffer);
nqp::push($fresh, 7);
nqp::bindattr($over-buffer, List, '$!reified', $fresh);
is cont(slot0($over-buffer)), 0, 'an Array bound over a fresh buffer holds its bare values';

my $copy := nqp::clone(nqp::getattr(@array, List, '$!reified'));
is cont(nqp::atpos($copy, 0)), 1, "a clone of an Array's storage keeps the Scalars";
my $buffer-copy := nqp::clone($buffer);
is cont(nqp::atpos($buffer-copy, 0)), 0, 'a clone of a fresh buffer stays bare';
