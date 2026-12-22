# `<seq>.flat(:hammer)`, `<seq>.any` and `%h.values` chained in expressions
# take short lanes in front of the call's probe chain; the answers and the
# containers they hand out are the general path's.
use Test;

plan 25;

sub nested(%h) { %h.values.flat(:hammer).sort.join(',') }
my %nest = a => [1, [2, 3]], b => [4], c => 5;
is nested(%nest), '1,2,3,4,5', '.values.flat(:hammer) flattens every level' for ^3;
is %nest.values.flat(:hammer).elems, 5, '... and counts the leaves';
is %nest.values.flat(:!hammer).elems, 3, 'a false :hammer keeps the arrays';
is %nest.values.flat.elems, 3, 'plain .flat keeps an itemized array';
is ((1, 2), (3, (4, 5))).Seq.flat.join(','), '1,2,3,4,5', '.flat on a Seq flattens lists';

sub has-code(%b) { %b.values.flat(:hammer).any ~~ Callable:D }
nok has-code(%(min => [0e0], max => [1e0])), 'no Callable among numbers';
ok has-code(%(min => [0e0, { 1 }], max => [1e0])), 'a Callable inside an array';
ok has-code(%(min => &say, max => [1e0])), 'a Callable as the value';

my %h = a => 1, b => 2;
ok ?(%h.values.any == 2), '.any over .values';
nok ?(%h.values.all == 2), '.all over .values';
ok ?(%h.values.one == 2), '.one over .values';
ok ?(%h.values.none == 3), '.none over .values';
isa-ok %h.values.any, Junction, '.any makes a Junction';

$_++ for %h.values;
is %h.sort.map(*.value).join(','), '2,3', '.values on a variable hands out the containers';
.value = 9 for %h.pairs;
is %h<a>, 9, '... and so does .pairs';
my @a = 1, 2;
$_ *= 2 for @a.values;
is @a, '2 4', '... and .values on an array';

my $calls = 0;
my $s = (1..3).map({ $calls++; ($_, [$_]) });
is $s.flat(:hammer).join(','), '1,1,2,2,3,3', '.flat(:hammer) on a deferred map';
is $calls, 3, '... runs the callback once per element';
is (1..3).map({ [$_, $_] }).flat(:hammer).elems, 6, '... inline';

is (gather { take $_ for 1..* }).flat.head(3).join(','), '1,2,3', '.flat on an endless gather stays lazy';
is (gather { take (1, 2); take 3 }).flat(:hammer).join(','), '1,2,3', 'a finite gather with :hammer';

my %opt = hammer => True;
is %nest.values.flat(|%opt).elems, 5, 'a spread :hammer';
is ((1, [2, 3]),).Seq.flat(:hammer).elems, 3, 'a parenthesized Seq';
