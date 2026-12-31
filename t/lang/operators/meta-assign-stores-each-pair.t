use Test;

plan 36;

# `X OP=` and `Z OP=` store each pair before the next one is computed.
{
    my @b = 1, 2;
    (@b, @b) X+= 1;
    is @b, [2], 'an array met twice under X';
    @b = 1, 2;
    (@b, @b) Z+= (1, 1);
    is @b, [2], 'and under Z';
}
{
    my $a = 1;
    ($a, $a) X+= 1;
    is $a, 3, 'a scalar met twice under X';
    $a = 1;
    ($a, $a) Z+= 1, 5;
    is $a, 7, 'and under Z';
    $a = 1;
    ($a, $a) X+= 1, 2;
    is $a, 7, 'with two values each';
    $a = 'x';
    ($a, $a) X~= 'a', 'b';
    is $a, 'xabab', 'in the order of the pairs';
    ($a, $a) X= 7, 8;
    is $a, 8, 'a plain assignment';
}
{
    my @a = 1, 2;
    (@a[0], @a[0]) X*= 3;
    is @a, [9, 2], 'an element met twice';
    @a[0, 0] Z+= 1, 2;
    is @a, [12, 2], 'a slice that names an element twice';
    my %h = a => 1;
    (%h<a>, %h<a>, %h<b>) X+= 1;
    is-deeply %h, {a => 3, b => 1}, 'elements of a hash';
}
{
    my ($a, $b) = 1, 2;
    ($a, $b) X+= $a, $b;
    is ($a, $b), (4, 12), 'the right side reads what is stored';
    ($a, $b) = 1, 2;
    ($a, $b) Z+= $b, $a;
    is ($a, $b), (3, 5), 'so under Z';
    ($a, $b) = 1, 2;
    ($a, $b) Z= $b, $a;
    is ($a, $b), (2, 2), 'and in a plain assignment';
}
{
    my @a = 1, 2;
    @a X+= 1, 2;
    is @a, [4, 5], 'an array on the left';
    @a = 1, 2;
    @a Z+= @a;
    is @a, [2, 4], 'and on both sides';
    my $r = (@a[0, 1] X+= 3);
    is $r, (5, 7), 'the value of the assignment';
}

# A routine as the operator.
{
    my &f = -> $x, $y { $x * 10 + $y };
    my $a = 1;
    ($a, $a) X[&f]= 1;
    is $a, 111, 'X with a routine';
    $a = 1;
    ($a, $a) Z[&f]= 1, 2;
    is $a, 112, 'Z with a routine';
    sub infix:<foo>($x, $y) { $x + $y }
    $a = 1;
    ($a, $a) Xfoo= 1, 2;
    is $a, 7, 'X with an operator of the program';
}
{
    my &f = -> $x, $y { $x + $y };
    my @a = 1, 2;
    (@a, @a) >>[&f]=>> 1;
    is @a, [3, 4], 'a hyper assignment of arrays';
    my $a = 1;
    ($a, $a) >>[&f]=>> 1;
    is $a, 3, 'of scalars';
    $a = 1;
    ($a, $a) >>[&f]=<< (1, 2);
    is $a, 4, 'with a value for each';
    @a = 1, 2;
    @a >>[&f]=>> 1;
    is @a, [2, 3], 'of one array';
}
{
    my $x = 0;
    ($x, $x) X||= 5, 6;
    is $x, 5, 'an operator that answers its left side';
}

# An element that is not there yet.
{
    my %h;
    (%h<a>, %h<a>) X+= 2, 3;
    is-deeply %h, {a => 5}, 'each target steps a container of its own';
    my %g;
    %g<a a> X+= 2;
    is-deeply %g, {a => 2}, 'so in a slice';
}

# An operator that keeps a defined left side reads what the pair before stored.
{
    my %h;
    %h<x y> X//= (1, 2);
    is-deeply %h, {x => 1, y => 1}, 'X//= over missing keys';
    my %g;
    %g<x y> X||= (1, 2);
    is-deeply %g, {x => 1, y => 1}, 'X||= over missing keys';
    my @b;
    @b[0, 1] X//= 3, 4;
    is-deeply @b, [3, 3], 'X//= over missing elements';
}

# The right side, or an element, is another name of what is stored.
{
    my @a = 1, 2;
    my $r := @a;
    @a X+= $r;
    is-deeply @a, [4, 12], 'the array under another name';
    my @b = 1, 2;
    sub same { @b }
    @b X+= same;
    is-deeply @b, [4, 12], 'the array a routine answers';
    my @c = 1, 2;
    my \e = @c[0];
    @c X+= e;
    is-deeply @c, [2, 4], 'an element under another name';
    my @d = 1, 2;
    @d[1] := @d[0];
    @d X+= 1;
    is-deeply @d, [3, 3], 'elements bound to each other';
    @d Z+= 1;
    is-deeply @d, [4, 4], 'which stay bound';
    my $x = 1;
    my $y := $x;
    $x X+= ($y, $y);
    is $x, 4, 'a scalar under another name';
    my Int @e = 1, 2;
    throws-like { sink @e X~= 'x' }, X::TypeCheck::Assignment, 'a typed array checks its elements';
}
