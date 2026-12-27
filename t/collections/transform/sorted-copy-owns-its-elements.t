use Test;

# `my @b = @a.reverse` copies values (#24442): the call site reads them bare,
# and neither array sees a write to the other. Where the list itself is used,
# its elements are still those of the array.

plan 13;

sub declared(@a) {
    my @r = @a.reverse;
    my @s = @a.sort;
    my Int @t = @a.sort;
    @r[0] = 90; @s[0]++; @t[1] = 70;
    (@a.List, @r.List, @s.List, @t.List)
}
for ^2 {
    my @a = 3, 1, 2;
    my ($a, $r, $s, $t) = declared(@a);
    is-deeply $a, (3, 1, 2), 'the source stays as it was';
    is-deeply ($r, $s, $t), ((90, 1, 3), (2, 2, 3), (1, 70, 3)), 'each copy is its own';
}

sub assigned(@a) {
    my @s;
    @s = @a.sort;
    @a[0] = 50;
    @s
}
is-deeply assigned([3, 1, 2]), [1, 2, 3], 'an assignment to a declared array';

sub itself(@a) {
    @a = @a.reverse;
    @a[0] = 7;
    @a
}
is-deeply itself([1, 2, 3]), [7, 2, 1], 'an array assigned its own reverse';

{
    my @bound = 1, 2, 3;
    my $x := @bound[2];
    my @copy = @bound.reverse;
    @copy[0] = 9;
    is $x, 3, 'an element with a variable bound to it is copied';
    $x = 5;
    is @copy[0], 9, '... in either direction';
}

{
    my @holes;
    @holes[2] = 1;
    my @copy = @holes.reverse;
    is-deeply @copy[0], 1, 'an array with holes';
    @copy[1] = 4;
    nok @holes[1].defined, '... is not filled through the copy';
}

{
    my @a = 3, 1, 2;
    @a.sort.map({ $_ = 9 });
    is-deeply @a, [9, 9, 9], 'the list itself still holds the elements of the array';
    my @b = 3, 1, 2;
    $_++ for @b.reverse;
    is-deeply @b, [4, 2, 3], '... also for a loop';
    my \list = @b.reverse;
    list[0] = 0;
    is-deeply @b, [4, 2, 0], '... and for a sigilless variable';
}
