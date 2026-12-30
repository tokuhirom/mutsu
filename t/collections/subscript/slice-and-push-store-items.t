use v6;
use Test;

# An element of an Array is a `$` container: a list, hash or range stored into
# one is one item from then on, whichever way it got there.

plan 24;

# The number of items `@e[$i]` gives to a list assignment and to `flat`.
sub items(Mu $element is raw) {
    my @b = $element;
    my $n = 0;
    $n++ for $element;
    (@b.elems, $n, flat($element, 0).elems).join(' ')
}

{
    my @a;
    @a[0, 1, 2, 3] = [1, 2], (3, 4, 5), {a => 1, b => 2}, 1..3;
    is items(@a[$_]), '1 1 2', "a slice assignment: @a[$_].^name()" for ^4;
    is @a[0].raku, '$[1, 2]', '... and .raku says so';
    my @b = @a[0];
    is @b.elems, 1, 'my @b = @a[0]';
}
{
    my @a;
    @a[0 .. 1] = (1..3), [1, 2];
    is items(@a[0]), '1 1 2', 'a range of indices';
    is items(@a[1]), '1 1 2', '... its second element';
}
{
    my @i = 0, 1;
    my @a;
    @a[@i] = (1..3), [1, 2];
    is items(@a[0]), '1 1 2', 'an array of indices';
    @a[*-1, *-2] = [1, 2], (1..3);
    is items(@a[1]), '1 1 2', 'indices from the end';
}
{
    my $r = [];
    $r[0, 1] = (1..3), [1, 2];
    my @b = $r[1];
    is @b.elems, 1, 'an array in a scalar';
}
{
    my class C { has @.a; method m { @!a[0, 1] = (1..3), [1, 2]; self } }
    my @b = C.new.m.a[0];
    is @b.elems, 1, 'an attribute';
}
{
    my @a;
    @a.push(1..3);
    is items(@a[0]), '1 1 2', '.push of a range';
    push @a, 1..4;
    is items(@a[1]), '1 1 2', 'push';
    @a.unshift(1..5);
    is items(@a[0]), '1 1 2', '.unshift';
    is @a.elems, 3, 'three elements';
    @a.append(1..3);
    is @a.elems, 6, '.append takes the range apart';
    is @a[0].elems, 5, 'the range is still one';
    is @a[0].raku, '1..5', '... and looks like one';
}
{
    my @a;
    @a[1;0] = 1..3;
    is items(@a[1][0]), '1 1 2', 'an element of two dimensions';
    my @s[2, 2];
    @s[1;0] = 1..3;
    my @b = @s[1;0];
    is @b.elems, 1, '... of a shaped array';
}
{
    my @a = 1, 2;
    my @r := (@a[0, 1] = [1, 2], [3]);
    my @b = @r[0];
    is @b.elems, 1, 'the result of the slice assignment holds the elements';
    @a[0][0] = 9;
    is-deeply @a, [[9, 2], [3]], '... which can still be changed';
    @a[0] := [1, 2];
    @b = @a[0];
    is @b.elems, 2, 'a bound element is the list itself';
}
