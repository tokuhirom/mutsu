use Test;

# `$k = @a.sort` keeps the elements' containers, and is answered from the
# Array itself after the first calls.

plan 28;

my @a = 3, 1, 2;
my ($s, $r, $f, $g);
for ^300 {
    $s = @a.sort;
    $r = @a.reverse;
    $f = sort(@a);
    $g = reverse(@a);
}
is $s.join(','), '1,2,3', '.sort';
is $r.join(','), '2,1,3', '.reverse';
is $f.join(','), '1,2,3', 'sort()';
is $g.join(','), '2,1,3', 'reverse()';
is $s.^name, 'Seq', 'a Seq';
is @a.join(','), '3,1,2', 'the array keeps its order';

is (@a.max, @a.min, @a.sum), (3, 1, 6), 'max, min and sum afterwards';
is max(@a), 3, 'and max()';
my $m = @a.max;
$m = 9;
is @a.join(','), '3,1,2', 'max answers a value';

sub sorted(@l) { my $k = @l.sort; $k }
sorted(@a) for ^300;
is sorted([<b a c>]).join, 'abc', 'strings';
is sorted([2.5, 1e0, 2]).join(' '), '1 2 2.5', 'mixed numbers';
is sorted([]).elems, 0, 'an empty array';
is sorted([9, '8', 7]).join(' '), '7 8 9', 'a number beside a string';
is sorted((3, 1)).join, '13', 'a List';

{
    my $k = @a.sort;
    $_ *= 10 for @$k;
    is @a.join(','), '30,10,20', 'a write to an item reaches the array';
}

class P {
    has $.n;
    method Str { "p$!n" }
}
is sorted([P.new(n => 2), P.new(n => 1)]).map(*.n).join, '12', 'objects order by their Str';

my @h;
@h[2] = 1;
my $rh;
$rh = @h.reverse for ^3;
is $rh.elems, 3, 'an array with holes';
nok $rh[2].defined, 'whose holes are undefined';

{
    my $k = @a.reverse;
    my @seen = $k.cache;
    is @seen.join(','), '20,10,30', 'a cached Seq';
    is $k.join(','), '20,10,30', 'reads again';
}

my @n = 5, 4;
my $before = @n.sort;
is $before.join(','), '4,5', 'before augmenting';
is (sub { my $k = @n.sort.reverse; $k })().join(','), '5,4', 'a chain';

sub largest(@l) { max(@l) }
sub smallest(@l) { min(@l) }
(largest(@n), smallest(@n)) for ^300;
is (largest([1, 5, 2]), smallest([4, 3])), (5, 3), 'max() and min() of an array';
is (largest([]), smallest([])), (-Inf, Inf), 'of an empty one';
is largest([1, Any, 3]), 3, 'an undefined element';
is largest([[1, 2], [1, 3]]), [1, 3], 'lists in an array';
is largest([P.new(n => 1), P.new(n => 2)]).n, 2, 'objects in an array';
is largest(['a', 'c', 'b']), 'c', 'strings';
