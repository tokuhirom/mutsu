use Test;

# Junction.map takes the junction as one item instead of threading over its
# values, on every call route.

is (1|2).map(*+1).raku, '(any(2, 3),).Seq', 'map on an any-junction';
is (1|2).map({ $_.^name }).join, 'Junction', 'the block sees the junction';
my $m = 'map';
is (1|2)."$m"(*+1).raku, '(any(2, 3),).Seq', 'dynamic .map';
is (1&2).map(-> $x { $x * 2 }).raku, '(all(2, 4),).Seq', 'map on an all-junction';
is (1|2).map(*+1).^name, 'Seq', 'answers a Seq';
my $c = 0;
(1|2|3).map({ $c++ }).eager;
is $c, 1, 'the block runs once';
my $j = 1|0;
is $j.map(*.so).raku, '(Bool::True,).Seq', 'map on a junction in a variable';

class C { method map(|) { 'user' } }
is C.new.map(*+1), 'user', 'a user map is untouched';

done-testing;
