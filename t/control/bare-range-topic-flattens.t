use Test;

# `$_` bound to a value of a literal list or to a call's answer has no container
# of its own, so a Range or a Set in it is a list there (#23782). An element of
# an array is in a container and stays one item.

plan 12;

is-deeply map({ [$_] }, 1..3, 9).List, ([1, 2, 3], [9]), 'map over a Range among the values';
is-deeply (1..3, 9).map({ my @b = $_; @b.elems }).List, (3, 1), '@-assignment in a map block';
is (1..3, 9).grep({ my @b = $_; @b.elems > 1 }).elems, 1, 'in a grep block';
is-deeply (1..3, 9).first({ my @b = $_; @b.elems > 1 }), 1..3, 'in a first block';

my @seen;
for 1..3, 9 { my @b = $_; @seen.push: (@b.elems, [$_].elems) }
is-deeply @seen, [(3, 3), (1, 1)], 'for over a literal list';

given 1..3 { is [$_].elems, 3, 'given a Range' }
for set(1, 2), 9 { @seen = $_; last }
is @seen.elems, 2, 'a Set in an @-assignment';

my @array = (1..3), 9;
is-deeply @array.map({ [$_].elems }).List, (1, 1), 'an element of an array is one item';
is-deeply @array[0, 1].map({ [$_].elems }).List, (1, 1), 'and so is one of a slice';
my @loop;
for @array { @loop.push: [$_].elems }
is-deeply @loop, [1, 1], 'and in a for loop';
my $range = 1..3;
is-deeply ($range, 2).map({ [$_].elems }).List, (1, 1), 'a variable in the list is one item';
for 1..3, 2 { for 5 { }; is [$_].elems, 3, 'after an inner loop'; last }
