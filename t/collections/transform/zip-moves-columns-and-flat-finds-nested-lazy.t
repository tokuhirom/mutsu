use Test;

# A zip hands each column's elements to its rows without extra copies, and
# `.flat` looks for a not-yet-run Seq only below elements that can hold one
# (#23292, #23293). Neither may change what a program sees.

plan 19;

# Rows of a mutable Array alias its elements.
{
    my @a = 1, 2, 3;
    my @b = <a b c>;
    for @a Z @b -> ($x is rw, $y) { $x = $x ~ $y }
    is @a.join(' '), '1a 2b 3c', 'a row element aliases the Array element';
    is (@a Z @a).map(*.join).join(' '), '1a1a 2b2b 3c3c', 'one Array as both columns';
    is @a.elems, 3, 'the operand keeps its elements';
}

# Column shapes.
is ((1, 2, 3) Z <a b>).raku, '((1, "a"), (2, "b")).Seq', 'the shortest column ends the zip';
is ((1, 2, *) Z <a b c d>).map(*.join).join(' '), '1a 2b 2c 2d', 'a trailing * repeats the last element';
is (<a b c d> Z (1, 2, *)).map(*.join).join(' '), 'a1 b2 c2 d2', 'the same on the right';
is ((1..*) Z <a b c>).map(*.join).join(' '), '1a 2b 3c', 'an infinite Range column';
is (<a b c> Z (1..*).map(* * 2)).map(*.join).join(' '), 'a2 b4 c6', 'a lazy Seq column';
is ((gather { take $_ for 1..2 }) Z <a b c>).map(*.join).join(' '), '1a 2b', 'a gather that ends first';
is ((1, 2, 3) Z+ (10, 20, 30)).join(' '), '11 22 33', 'zip with an operator';
is ((1, 2) Z <a b> Z (True, False)).map(*.join('-')).join(' '), '1-a-True 2-b-False', 'three columns';
is ([Z] (1, 2), (3, 4)).map(*.join).join(' '), '13 24', 'the reduction form';

# `.flat` over rows of element containers.
{
    my @a = 1, 2;
    my @b = <x y>;
    my @f = (@a Z @b).flat.Array;
    is @f.join(' '), '1 x 2 y', 'the rows flatten';
    @f[0] = 9;
    is @a[0], 1, '.Array copied the values';
    is (@a Z @b).flat.Array.push('z').join, '1x2yz', 'the result is an Array of its own';
}

# A deferred Seq below a list is still found, at any position and depth.
is ((1, 2), (3, 4).map(* + 1)).flat.join(' '), '1 2 4 5', 'a deferred Seq after a leaf-only row';
is ((1, ('a', (5, 6).map(* * 2))),).flat.join(' '), '1 a 10 12', 'a deferred Seq two levels down';
{
    my $s = (1, 2).map(* + 1);
    is ((0, $s), 7).flat.map(*.elems).join(' '), '1 2 1', 'an itemized deferred Seq stays one element';
}

# More rows than the walk's inline record holds, some of them shared.
{
    my \row = (1, (2, 3).map(* + 1).cache);
    is (row xx 40).flat.sum, 40 * 8, 'forty references to one row holding a deferred list';
}
