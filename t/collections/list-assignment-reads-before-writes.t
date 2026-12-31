use Test;

# The targets of a list assignment name their containers before the first of
# them is written.

plan 33;

{
    my $i = 1;
    my @a = [1, 2], [3, 4];
    ($i, @a[$i][$i]) = 0, 9;
    is-deeply @a, [[1, 2], [3, 9]], 'subscripts read a scalar before it is assigned';
    is $i, 0, '... and it is assigned';
}
{
    my $i = 1;
    my @a;
    ($i, @a[$i;$i]) = 0, 9;
    is @a[1;1], 9, 'the dimensions of a subscript too';
    $i = 1;
    ($i, @a[$i + 1][0]) = 0, 8;
    is @a[2][0], 8, 'an expression over the scalar too';
}
{
    my $i = 1;
    my @a = [1, 2], [3, 4];
    ($i, @a[$i - 1][* - $i]) = 0, 9;
    is-deeply @a, [[1, 9], [3, 4]], 'a WhateverCode over it too';
}
{
    my $s = 'k';
    my %h = k => { :1a }, j => { :2a };
    ($s, %h{$s}<a>, %h{$s}<b>) = 'j', 5, 6;
    is-deeply %h, %(k => { :5a, :6b }, j => { :2a }), 'the keys of a hash';
}
{
    my @a = [1, 2], [3, 4];
    my $i = 1;
    for ^2 { ($i, @a[$i][$i]) = $i - 1, 9 }
    is-deeply @a, [[9, 2], [3, 9]], 'each round of a loop reads it again';
}

{
    my $l = [[1, 2], 3];
    my $k = $l;
    ($l, $l[0][1], $l[0;0]) = 7, 8, 9;
    is $l, 7, 'a scalar and elements of what it held';
    is-deeply $k, [[9, 8], 3], '... which are written in the old array';
}
{
    my $r = [[1, 2], 3];
    my $o = $r;
    ($r, @$r[1], @($r[0])[0]) = 5, 6, 7;
    is $r, 5, 'the same through @$r';
    is-deeply $o, [[7, 2], 6], '... and @($r[0])';
}
{
    my class A { has $.x is rw }
    my $a = A.new(x => A.new(x => 1));
    my $o = $a.x;
    ($a.x, $a.x.x) = 3, 4;
    is $a.x, 3, 'an accessor';
    is $o.x, 4, '... and one of the object it held';
}

# An array or a hash that a scalar holds takes the rest of the list.
{
    my $r = [1, 2];
    my $a;
    ($a, @$r) = 5, 6, 7;
    is-deeply $r, [6, 7], '@$r takes the rest';
    is $a, 5, '... after the scalar';
    (@$r, $a) = 1, 2, 3;
    is-deeply $r, [1, 2, 3], '@$r first takes all';
    nok $a.defined, '... and leaves nothing';
}
{
    my $h = { a => 1 };
    my $a;
    ($a, %$h) = 5, 'b', 7;
    is-deeply $h, { b => 7 }, '%$h takes the rest';
}
{
    my $r = [1, 2];
    my $o = $r;
    ($r, @$r) = 5, 6, 7;
    is $r, 5, 'a scalar and the array it held';
    is-deeply $o, [6, 7], '... which takes the rest';
}
{
    sub fill($r) { my $a; ($a, @$r) = 5, 6, 7; $a }
    my @x = 1;
    is fill(@x), 5, 'in a routine';
    is-deeply @x, [6, 7], '... with an array that a parameter holds';
}

# An accessor named `list` or `hash` is no array.
{
    my class Holder { has $.list is rw = 1; has $.hash is rw = 1 }
    my $o = Holder.new;
    my $a;
    ($a, $o.list) = 5, 6, 7;
    is-deeply $o.list, 6, 'an accessor named list takes one value';
    ($o.hash, $a) = 5, 6;
    is-deeply $o.hash, 5, '... and one named hash';
    is $a, 6, '... which leaves the next to the scalar';
    my $r = [1, 2];
    ($a, $r.list) = 5, 6, 7;
    is-deeply $r, [6, 7], '.list of an array takes the rest';
}

# A subscript after one that runs code reads what that left.
{
    my $i = 0;
    my @a = [1, 2, 3], [4, 5, 6];
    ($i, @a[$i++][$i]) = 5, 9;
    is-deeply @a, [[1, 9, 3], [4, 5, 6]], '@a[$i++][$i]';
    $i = 0;
    @a = [1, 2, 3], [4, 5, 6];
    ($i, @a[$i][$i++]) = 5, 9;
    is-deeply @a, [[9, 2, 3], [4, 5, 6]], '@a[$i][$i++]';
    $i = 0;
    @a = [1, 2, 3], [4, 5, 6];
    ($i, @a[$i++; $i]) = 5, 9;
    is-deeply @a, [[1, 9, 3], [4, 5, 6]], '@a[$i++; $i]';
    is $i, 5, '... whose subscripts run once';
}
{
    my $i = 0;
    my %h = a => [1, 2, 3];
    ($i, %h{do { $i++; 'a' }}[$i]) = 5, 9;
    is-deeply %h<a>, [1, 9, 3], 'a block as the first subscript';
    is $i, 5, '... that runs once';
    my @seen;
    my sub at($x) { @seen.push($x); $x }
    $i = 0;
    my @a = [1, 2], [3, 4];
    ($i, @a[at($i)][at($i + 1)]) = 5, 9;
    is-deeply @seen, [0, 1], 'routines as subscripts run once, in order';
}
