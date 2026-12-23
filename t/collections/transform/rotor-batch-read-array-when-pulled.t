use Test;

# `.rotor` and `.batch` of an Array, kept in a scalar, read the Array as they
# are pulled and hand out its containers.

plan 14;

{
    my @b = 1, 2, 3, 4;
    my $r = @b.rotor(2);
    @b.push(5, 6);
    is-deeply $r.List, ((1, 2), (3, 4), (5, 6)), '.rotor sees a later push';
}
{
    my @b = 1, 2, 3, 4;
    my $r = @b.batch(2);
    @b.push(5, 6);
    is-deeply $r.List, ((1, 2), (3, 4), (5, 6)), '.batch sees a later push';
}
{
    my @b = 1, 2, 3, 4;
    my $r := @b.rotor(2);
    @b.push(5, 6);
    is-deeply $r.List, ((1, 2), (3, 4), (5, 6)), 'a bound .rotor sees it too';
}
{
    my @b = 1, 2, 3, 4;
    my $r = @b.values.rotor(2);
    @b.push(5, 6);
    is-deeply $r.List, ((1, 2), (3, 4), (5, 6)), '.values.rotor sees a later push';
}
{
    my @b = 1, 2, 3, 4;
    my $r = @b.values.batch(2);
    @b.push(5, 6);
    is-deeply $r.List, ((1, 2), (3, 4), (5, 6)), '.values.batch sees a later push';
}
{
    my @b = 1, 2, 3, 4;
    my $r = @b.rotor(2, :partial);
    @b.push(5);
    .[0] = 9 for $r<>;
    is-deeply @b, [9, 2, 9, 4, 9], 'a write through .rotor reaches old and pushed elements';
}
{
    my @b = 1 .. 6;
    my $r = @b.batch(4).List;
    $r[1][1] = 9;
    is-deeply @b, [1, 2, 3, 4, 5, 9], 'a write through .batch';
}
{
    my @b = 1 .. 6;
    my $r = @b.rotor(2 => 1).List;
    $r[1][1] = 9;
    is-deeply @b, [1, 2, 3, 4, 9, 6], 'a write through .rotor with a gap';
}
{
    my @b = 1 .. 6;
    my $r = @b.rotor(3 => -1, :partial).List;
    $r[1][1] = 9;
    is-deeply @b, [1, 2, 3, 9, 5, 6], 'a write through .rotor with an overlap';
    is $r[1][1], 9, '... is seen through the list';
}
{
    my @b = 1 .. 4;
    my @r = @b.rotor(2);
    @b[0] = 7;
    is @r.elems, 2, 'an array assigned from .rotor is filled at once';
}
{
    my @s[4] = 1, 2, 3, 4;
    is-deeply @s.values.rotor(3, :partial).List, ((1, 2, 3), (4,)), 'a shaped array';
    is-deeply @s.values.batch(3).List, ((1, 2, 3), (4,)), '... .batch';
}
{
    my int @n = 1, 2, 3, 4;
    is-deeply @n.values.batch(3).List, ((1, 2, 3), (4,)), 'a native array';
}
