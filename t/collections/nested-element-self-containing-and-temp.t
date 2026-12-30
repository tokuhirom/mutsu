use Test;

# `temp` and `let` on an element that is given an Array or a Hash, and an Array
# that holds itself.

plan 13;

{
    my @a = 1, 2; my %h = a => 1;
    { temp %h<a> = @a; is-deeply %h<a>, [1, 2], 'inside the block' }
    is-deeply @a, [1, 2], '`temp` leaves the assigned Array alone';
    is-deeply %h, {a => 1}, 'and restores the entry';
    { temp @a[0] = %h; 1 }
    is-deeply @a, [1, 2], 'an element of an Array is restored';
    is-deeply %h, {a => 1}, 'the assigned Hash is as it was';
    { temp %h<z> = @a; 1 }
    is-deeply @a, [1, 2], 'a new entry';
    { let %h<a> = @a; Nil }
    is-deeply @a, [1, 2], '`let` leaves the assigned Array alone';
    is-deeply %h<a>, 1, 'and restores the entry';
}
{
    my @a = 1, 2; my $r = [5, 6];
    { temp @a[0] = $r; 1 }
    is-deeply $r, [5, 6], 'an Array in a scalar is as it was';
    is-deeply @a, [1, 2], 'and the element is restored';
}
{
    my @a = 1, 2; my $s = @a;
    @a[0] = $s;
    is @a[0][0][0][1], 2, 'an Array that holds itself can be read at depth';
    @a[0, 1] = $s, 5;
    is @a[0][0][1], 5, 'and written by a slice';
    is @a.elems, 2, 'its size stays';
}
