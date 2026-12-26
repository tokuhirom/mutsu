use Test;

plan 13;

# `.lazy` reads an element of its array when that element is asked for, so a
# write or a push before that is seen (#23277).
{
    my @a = 1..3;
    my $l = @a.lazy;
    @a[0] = 9;
    is $l[0], 9, 'the .lazy of an array';
    @a[2] = 8;
    is $l[2], 8, '... an element that was not read yet';
    @a[0] = 7;
    is $l[0], 7, '... and one that was, whose container it holds';
}
{
    my @a = 1..3;
    my @l = lazy @a;
    @a[2] = 9;
    is @l[2], 9, 'stored in an array';
}
{
    my @a = 1..3;
    my @l = lazy @a.map(* + 1);
    @a[0] = 9;
    is @l[0], 10, 'a map behind lazy';
    @a.push: 4;
    is @l[3], 5, '... sees a push';
    ok @l.is-lazy, '... and is lazy';
}
{
    my @a = 1..3;
    my $l = @a.lazy.map(* + 1).map(* + 1);
    @a[2] = 9;
    is $l[2], 11, 'maps after .lazy';
}
{
    my @a = 1..3;
    my @l = lazy @a.grep(* > 1);
    @a[0] = 9;
    is @l[0], 9, 'a grep behind lazy';
}
{
    my int @a = 1, 2, 3;
    my $l = @a.lazy;
    @a[2] = 9;
    is $l[2], 9, 'a native array';
}
{
    my @a = 1..3;
    $_++ for @a.lazy;
    is @a, [2, 3, 4], 'a loop over .lazy writes the elements';
    my $l = (@a.lazy, 4);
    is $l.elems, 2, 'a lazy list in a list is one item';
    ok @a.lazy.iterator.is-deterministic, 'its iterator is deterministic';
}
