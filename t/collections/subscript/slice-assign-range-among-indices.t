use v6;
use Test;

# A range among the indices of a slice assignment names its positions, as a
# list there does.
plan 15;

my @a = 1..5;
@a[1..2, 4] = 7, 8, 9;
is-deeply @a, [1, 7, 8, 4, 9], 'a range, then an index';
@a = 1..5;
@a[^2, 3..4] = 6..9;
is-deeply @a, [6, 7, 3, 8, 9], 'two ranges';
@a = 1..5;
is-deeply (@a[1..2, 4] = 7, 8, 9), ((7, 8), 9), 'the value of the assignment is nested';
@a = 1..5;
@a[1..2, *-1] = 7, 8, 9;
is-deeply @a, [1, 7, 8, 4, 9], 'with an index from the end';
my @new;
@new[0..1, 3] = 7, 8, 9;
is-deeply @new, [7, 8, Any, 9], 'the array grows';

@a = 1..5;
my $range = 1..2;
@a[$range, 4] = 7, 8;
is-deeply @a, [1, 2, 7, 4, 8], 'a range in a scalar is one index, its number of elements';

@a = 1..5;
@a[(0, 1), 2, 3] = 7, 8;
is-deeply @a, [7, 8, Any, Any, 5], 'too few values: the rest is undefined';

my @deep = [1, 2, 3],;
@deep[0][0..1, 2] = 7, 8, 9;
is-deeply @deep, [[7, 8, 9],], 'one level down';
@deep[0][(0, 1), 2] = 4, 5, 6;
is-deeply @deep, [[4, 5, 6],], '... with a list';
my @deeper = [[1, 2, 3],],;
@deeper[0][0][0..1, 2] = 7, 8, 9;
is-deeply @deeper[0][0], [7, 8, 9], 'two levels down';
my %h = x => [1, 2, 3];
%h<x>[0..1, 2] = 7, 8, 9;
is-deeply %h<x>, [7, 8, 9], 'an array in a hash';

my @shaped[5] = 1..5;
@shaped[1..2, 4] = 7, 8, 9;
is @shaped, '1 7 8 4 9', 'a shaped array';
dies-ok { @shaped[(1, 2), 7] = 7, 8, 9 }, '... does not grow';

my Int @typed = 1..5;
dies-ok { @typed[1..2, 4] = 7, 'x', 9 }, 'the element type is checked';

@a = 1..5;
is-deeply @a[$range, 4], (3, 5), 'reading by a range in a scalar';
