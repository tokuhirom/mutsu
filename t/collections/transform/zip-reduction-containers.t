use Test;

# The rows of `[Z]` and of a zip of three lists hold the elements' containers.

plan 7;

{
    my @a = [1, 2], [3, 4];
    my @t = [Z] @a;
    @t[0][0] = 9;
    is-deeply @a, [[9, 2], [3, 4]], 'a write through a row of [Z] @a';
    .[1]++ for [Z] @a;
    is-deeply @a, [[9, 2], [4, 5]], 'a loop over [Z] @a';
    my @copy = ([Z] @a).map(*.Array);
    @copy[0][0] = 0;
    is @a[0][0], 9, 'a copied row is its own';
}
{
    my @a = 1, 2;
    my @b = 3, 4;
    my @c = 5, 6;
    my @rows = @a Z @b Z @c;
    @a[0] = 9;
    is @rows[0], (9, 3, 5), 'a row of three lists sees a later write';
    for @a Z @b Z @c -> ($x is rw, $, $z) { $x = $z }
    is @a, (5, 6), 'an is rw parameter over three lists';
    is ([Z+] @a, @b, @c), (13, 16), 'an operator still reads values';
    is (@a Z @b Z @c), ((5, 3, 5), (6, 4, 6)), 'the rows';
}
