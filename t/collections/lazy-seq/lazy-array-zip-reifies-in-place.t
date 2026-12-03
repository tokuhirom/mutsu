use Test;

plan 12;

# A finite `Z` / `zip()` pulls a lazy-tailed Array's elements from the Array
# itself (rakudo: through its own iterator), so an Array whose every element
# was read turns eager, and one with elements left stays lazy (#20152). `X`,
# `roundrobin()` and a zip of only lazy columns leave it lazy. Each answer
# below is rakudo 2026.11's.

{
    my @a = lazy 1, 2, 3;
    my @z = @a Z 4, 5, 6;
    is @a.elems, 3, 'Z reading every element makes the array eager';
}
{
    my @a = lazy 1, 2, 3;
    my @z = @a Z 4, 5;
    ok @a.is-lazy, 'Z stopping short leaves it lazy';
}
{
    my @a = lazy 1, 2;
    my @z = (3, 4) Z @a;
    nok @a.is-lazy, '... as a right-hand column too';
}
{
    my @a = lazy gather { take 1; take 2 };
    my @z = (7, 8) Z @a;
    nok @a.is-lazy, 'a gather array read to its last take turns eager';
}
{
    my @a = lazy gather { take 1; take 2; take 3 };
    my @z = (4, 5) Z @a;
    ok @a.is-lazy, 'a gather array with a take left stays lazy';
}
{
    my @a = lazy 1, 2;
    my @z = zip(@a, 3..9);
    nok @a.is-lazy, 'zip() reifies like Z';
}
{
    my @a = lazy 1, 2;
    my @z = zip(3..4, @a);
    nok @a.is-lazy, '... as a later column too';
}
{
    my @a = lazy 1, 2;
    my @x = @a X 7;
    ok @a.is-lazy, 'X leaves it lazy';
}
{
    my @a = lazy 1, 2;
    my @z = @a Z (0..*);
    ok @a.is-lazy, 'a zip of only lazy columns leaves it lazy';
}
{
    my @a = lazy 1, 2;
    my @r = roundrobin(@a, (3,));
    ok @a.is-lazy, 'roundrobin() leaves it lazy';
}
{
    my @a = 1..*;
    my @z = @a Z 1, 2;
    ok @a.is-lazy, 'an infinite array stays lazy';
    is-deeply @a[^3], (1, 2, 3), '... and reads on from where the zip left it';
}
