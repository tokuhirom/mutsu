use Test;

# `sum`, `slip`, `list`, `map`, `head` and `tail` take `+values`: a lone list
# is the list, several arguments are one element each (#23245). Measured on
# rakudo 2026.09.

plan 30;

my \n = [3, 1, 2];
my @n = 3, 1, 2;
my $s = [3, 1, 2];

is sum(n), 6, 'sum of a sigilless list';
is sum($s), 6, 'sum of an itemized list';
is sum(n, 1), 4, 'sum counts a list among several arguments as its elems';
is sum(@n, 1), 4, 'and an array';
is sum((1, 2), (3, 4)), 4, 'and lists';
is-deeply sum(1..3, 1), 2..4, 'a range addend shifts';
is sum(1, 2, 3), 6, 'plain addends';
is sum((1 | 2), 3), 4 | 5, 'a junction addend threads';

is slip(n).elems, 3, 'slip of a list';
is slip(n, 4).elems, 2, 'slip of two arguments';
is slip(@n, 4).elems, 2, 'and with an array';
is-deeply slip(1..3).List, (1, 2, 3), 'slip of a range';
is slip($s).elems, 3, 'slip of an itemized list';

is list(n).elems, 3, 'list of a list';
is list(n, 4).elems, 2, 'list of two arguments';
is list(@n, 4).elems, 2, 'and with an array';
is-deeply list((1, 2), (3, 4)), ((1, 2), (3, 4)), 'lists stay elements';
is list($s).elems, 1, 'list of an itemized list';

is-deeply map({ $_ + 1 }, n).List, (4, 2, 3), 'map over a sigilless list';
is map({ $_ }, $s).elems, 1, 'map over an itemized list';

is-deeply head(2, n).List, (3, 1), 'head of a sigilless list';
is-deeply head(2, @n).List, (3, 1), 'head of an array';
is head(2, @n, 4).elems, 2, 'head of two arguments';
is-deeply head(2, @n, 4)[1], 4, 'the array is the first element';
is head(2, $s).elems, 1, 'head of an itemized list';
is-deeply tail(1, n).List, (2,), 'tail of a sigilless list';
is-deeply tail(2, (1, 2), (3, 4)).List, ((1, 2), (3, 4)), 'tail of two lists';
is head(2, 1..Inf).elems, 2, 'head of an infinite range';

sub inner(\v) { head(2, v) }
is-deeply inner(@n).List, (3, 1), 'a sigilless parameter';
is inner($s).elems, 1, 'a sigilless parameter bound to an itemized list';
