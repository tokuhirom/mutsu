use Test;
plan 6;

# `list($x, $y)` is the List `($x, $y)`: its items are the variables.

{ my ($x, $y) = 1, 2; list($x, $y)[0] = 9; is $x, 9, 'an item is written' }
{ my ($x, $y) = 1, 2; $_++ for list($x, $y); is "$x $y", '2 3', 'a loop writes the items' }
{ my ($x, $y) = 1, 2; my $l = list($x, $y); $l[1] = 7; is $y, 7, 'a List kept in a variable' }
{ my ($x, $y) = 1, 2; my @v = list($x, $y); @v[0] = 7; is $x, 1, 'an array copies' }
{ my @a = 1, 2; is list(@a, 3).elems, 2, 'an array is one item among several' }
{ my @a = 1, 2; is list(@a).elems, 2, 'a single array is the list' }
