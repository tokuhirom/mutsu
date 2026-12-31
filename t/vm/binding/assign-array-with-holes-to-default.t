use v6;
use Test;

plan 6;

# A hole of the source is copied as what it reads as there, not as the default
# of the target.

{
    my @a = 1, 2;
    @a[0]:delete;
    my @d is default(7) = 1;
    @d = @a;
    nok @d[0].defined, 'a deleted element';
    is @d[1], 2, '... and the next one';
}
{
    my @a = 1, 2;
    @a[3] = 4;
    my @d is default(7) = @a;
    nok @d[2].defined, 'a gap, in a declaration';
    ok @d[2]:exists, '... is an element of the copy';
}
{
    my @a is default(5) = 1, 2;
    @a[3] = 4;
    my @d is default(7) = 1;
    @d = @a.eager;
    is @d[2], 5, 'the default of the source is copied';
    is @d[9], 7, '... and the target keeps its own';
}
