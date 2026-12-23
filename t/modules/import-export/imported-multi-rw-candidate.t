use lib 't/lib';
use Test;
use ImportedRwCandidates;

plan 17;

# A call of an imported family remembers its winner by the arguments' types.
# A candidate with an `is rw` parameter also needs a container, which no type
# records, so the remembered winner must not be given to such a call.

is (irw-tag($_) for 1, 2, 3).join('|'), 'Int 1|Int 2|Int 3', 'the types rule the rw candidate out';

my $v = 'a';
is (irw-tag($v) for ^3).join('|'), 'rw a!|rw a!!|rw a!!!', 'a variable takes the rw candidate';
is $v, 'a!!!', 'and is written through';

# One call site, a container and a value in turn.
my @seen;
for ^2 {
    my $w = 'x';
    @seen.push: irw-tag($w), irw-tag('lit'), irw-tag(7);
}
is @seen.join('|'), 'rw x!|ro lit|Int 7|rw x!|ro lit|Int 7', 'a variable, a literal and an Int';

is (irw-add($_, 1) for ^4).join('|'), '1|2|3|4', 'a family without a proto';
my $s = 'n';
is (irw-add($s, $_) for 1, 2).join('|'), 'n1|n12', 'its rw candidate';
is $s, 'n12', 'which writes through';
is irw-add(3, 4), 7, 'and the other one again';
dies-ok { irw-add('lit', 1) }, 'a literal has no container';
is irw-add(3, 4), 7, 'after which the plain candidate still runs';

is (irw-arity(1, 2) for ^3).join('|'), 'two|two|two', 'the arity rules the rw candidate out';
my $n = 1;
is irw-arity($n) ~ $n, 'one2', 'and admits it';

is (irw-next($_) for 3, 9, 9, 3).join('|'), 'int 3|big int 9|big int 9|int 3', 'callsame among the others';

my $e = 4;
is irw-sub($e), 'even 6', 'a subset rw candidate';
is irw-sub(5), 'any 5', 'an odd literal';
is irw-sub(4), 'any 4', 'an even literal has no container';
is irw-sub($e) ~ " $e", 'even 8 8', 'the variable again';
