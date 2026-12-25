use Test;

# A prefix hyper iterates its operand, so the item the operand was read from
# does not reach the result (#24151).

plan 5;

my $n = [1, 2];
is-deeply (-«$n).raku, '[-1, -2]',              'an array in a scalar';
is-deeply (-«(1, 2).item).raku, '(-1, -2)',     'an itemized list';
is-deeply (!«$n).raku, '[Bool::False, Bool::False]', 'another operator';
my @b = -«$n;
is @b.elems, 2, 'assigned to an array it gives its elements';
is-deeply (-«[[2, 3], [4, 5]].item).raku, '[[-2, -3], [-4, -5]]', 'nested arrays';
