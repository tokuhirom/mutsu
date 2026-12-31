use v6;
use Test;

# An element bound to itself, or to an element bound to it, gets a container
# (#25827); it was a reference that led back to itself.

plan 17;

{
    my @a;
    @a[0] := @a[0];
    is-deeply @a.raku, '[Any]', 'an array element bound to itself reads as undefined';
    @a[0] = 3;
    is-deeply @a, [3], '... and can be assigned to';
    @a.push(4);
    is @a.elems, 2, '... and the array goes on';
}
{
    my %h;
    %h<a> := %h<a>;
    nok %h<a>.defined, 'a hash element bound to itself';
    %h<a> = 3;
    is-deeply %h, %(a => 3), '... and assigned to';
}
{
    my @a;
    my $p := @a[0];
    my $q := @a[1];
    @a[0] := $q;
    @a[1] := $p;
    @a[0] = 3;
    is-deeply (@a[0], @a[1]), (3, 3), 'two elements bound to each other';
}
{
    my @a = 1, 2;
    @a[0] := @a[0];
    @a[0] = 5;
    is-deeply @a, [5, 2], 'an element that is there';
}
{
    my @a;
    @a[0] := @a[0];
    @a[0]++;
    @a[0] += 4;
    is-deeply @a, [5], 'steps';
    my $x := @a[0];
    $x = 9;
    is @a[0], 9, 'a variable bound to the element afterwards';
}
{
    my @a;
    @a[0] := @a[0];
    @a[0] = Nil;
    nok @a[0].defined, 'Nil';
}
{
    my %h;
    %h<a><b> := %h<a><b>;
    %h<a><b> = 3;
    is %h<a><b>, 3, 'an element of an element';
}
{
    my @a;
    @a.BIND-POS(0, @a[0]);
    @a[0] = 3;
    is-deeply @a, [3], 'BIND-POS';
    my %h;
    %h.BIND-KEY('a', %h<a>);
    %h<a> = 3;
    is-deeply %h, %(a => 3), 'BIND-KEY';
}
{
    my @a;
    my @b;
    @a.BIND-POS(0, @b[0]);
    @a[0] = 4;
    is (@a, @b), ([4], [4]), 'BIND-POS to a missing element of another array';
    my @c;
    my %h;
    @c.BIND-POS(0, %h<k>);
    @c[0] = 5;
    is @c[0], 5, '... of a hash';
    is %h<k>, 5, '... stores there';
    my %i;
    my %j;
    %i.BIND-KEY('a', %j<k>);
    %i<a> = 6;
    is %j<k>, 6, 'BIND-KEY to a missing element of another hash';
}
