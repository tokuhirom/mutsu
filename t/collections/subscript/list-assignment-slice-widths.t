use Test;

# A slice among the targets of a list assignment takes one value for each of
# its elements, and the subscripts are read first (#23710).

plan 40;

{
    my %h; my $x;
    (%h<a b>, $x) = 1, 2, 3;
    is-deeply [%h<a>, %h<b>, $x], [1, 2, 3], 'a hash slice of words';
    ($x, %h<a b>) = 4, 5, 6;
    is-deeply [%h<a>, %h<b>, $x], [5, 6, 4], 'after a scalar';
    (%h{"a", "b"}, $x) = 1, 2, 3;
    is-deeply [%h<a>, %h<b>, $x], [1, 2, 3], 'a hash slice of strings';
    my @k = <a b>;
    (%h{@k}, $x) = 7, 8, 9;
    is-deeply [%h<a>, %h<b>, $x], [7, 8, 9], 'an array of keys';
    (%h{1..2}, $x) = 1, 2, 3;
    is-deeply [%h<1>, %h<2>, $x], [1, 2, 3], 'a Range of keys';
    my $h = {};
    ($h<a b>, $x) = 1, 2, 3;
    is-deeply [$h<a>, $h<b>, $x], [1, 2, 3], 'a hash in a scalar';
    (%h<a>, $x) = 5, 6;
    is-deeply [%h<a>, $x], [5, 6], 'one key takes one value';
}

{
    my @c; my $x; my @d;
    (@c[^2], $x) = 1, 2, 3;
    is-deeply [@c.List, $x], [(1, 2), 3], 'a Range';
    my @i = 1, 0;
    (@c[@i], @d) = 1, 2, 3, 4;
    is-deeply [@c.List, @d.List], [(2, 1), (3, 4)], 'an array of indices';
    (@c[(1, 0).Seq], @d) = 5, 6, 7;
    is-deeply [@c.List, @d.List], [(6, 5), (7,)], 'a Seq of indices';
    (@c[1..2], @c[0]) = 1, 2, 3;
    is-deeply @c.List, (3, 1, 2), 'followed by an element';
    (@c[*], $x) = 7, 8, 9, 10;
    is-deeply [@c.List, $x], [(7, 8, 9), 10], 'a Whatever';
    (@c[1..*], $x) = 1, 2, 3;
    is-deeply [@c.List, $x], [(7, 1, 2), 3], 'an endless Range';
    (@c[0..*-2], $x) = 4, 5, 6;
    is-deeply [@c.List, $x], [(4, 5, 2), 6], 'a Range up to the end';
    (@c[*-2, *-1], $x) = 1, 2, 3;
    is-deeply [@c.List, $x], [(4, 1, 2), 3], 'two from the end';
    (@c[*-1], $x) = 8, 9;
    is-deeply [@c.List, $x], [(4, 1, 8), 9], 'one from the end';
    my $r = (0, 1);
    (@c[|$r], $x) = 1, 2, 3;
    is-deeply [@c.List, $x], [(1, 2, 8), 3], 'a slip';
    (@c[@$r], $x) = 4, 5, 6;
    is-deeply [@c.List, $x], [(4, 5, 8), 6], 'the list in a scalar';
    (@c[$r], $x) = 1, 2, 3;
    is-deeply [@c.List, $x], [(4, 5, 1), 2], 'the scalar names one element';
    my $y;
    ($x, @c[()], $y) = 7, 8;
    is-deeply [$x, $y], [7, 8], 'an empty slice takes nothing';
    my @e;
    (@e[^3], $x) = 1, 2;
    is-deeply [@e.List, $x], [(1, 2, Any), Any], 'too few values';
}

{
    my @c; my $x;
    sub pair-of { 0, 1 }
    sub single { 1 }
    (@c[pair-of()], $x) = 1, 2, 3;
    is-deeply [@c.List, $x], [(1, 2), 3], 'a call that answers a list';
    (@c[single()], $x) = 5, 6;
    is-deeply [@c.List, $x], [(1, 5), 6], 'a call that answers an index';
    my @m = [1, 2], [3, 4];
    (@m[0;*], $x) = 7, 8, 9;
    is-deeply [@m[0].List, $x], [(7, 8), 9], 'a dimension of a matrix';
    (@m[1;0], $x) = 5, 6;
    is-deeply [@m[1].List, $x], [(5, 4), 6], 'an element of a matrix';
}

{
    my @c = 1, 2, 3;
    (@c[^2], @c[2]) = @c[1, 2, 0];
    is-deeply @c.List, (2, 3, 1), 'the values are read first';
    my @d;
    (@c[^2], @d) = 1..*;
    is-deeply [@c.List, @d[3]], [(1, 2, 1), 6], 'an endless right-hand side';
    my $x;
    (@c[^2], $x) = (gather { take $_ for 5..8 });
    is-deeply [@c.List, $x], [(5, 6, 1), 7], 'a gather';
    is-deeply ((@c[^2], $x) = 7, 8, 9).raku, '((7, 8), 9)', 'the value of the assignment';
}

# The subscripts are read before the right-hand side and before any write.
{
    my @c; my $i = 0;
    ($i, @c[$i]) = 1, 5;
    is-deeply [$i, @c.List], [1, (5,)], 'an index an earlier target writes';
    my %h; my $k = 'a';
    ($k, %h{$k}) = 'b', 5;
    is-deeply %h, {a => 5}, 'and a key';
    my @order;
    sub index { @order.push: 'index'; 0 }
    sub value { @order.push: 'value'; 5 }
    (@c[index], $i) = value, 6;
    is-deeply @order.List, ('index', 'value'), 'the subscript runs first';
    $i = 0;
    (@c[$i++], @c[$i++]) = 3, 4;
    is-deeply [$i, @c.List], [2, (3, 4)], 'and once';
    $i = 0;
    ($i, @c[^2]) = 1, 2, 3;
    is-deeply [$i, @c.List], [1, (2, 3)], 'a slice after a scalar';
}

{
    my ($a, $b, $c);
    (($a, $b), $c) = 1, 2, 3;
    is-deeply [$a, $b, $c], [1, 2, 3], 'a list of scalars';
    is-deeply ((($a, $b), $c) = 4, 5, 6).raku, '((4, 5), 6)', 'and its value';
    ($c, ($a, $b)) = 1, 2, 3;
    is-deeply [$a, $b, $c], [2, 3, 1], 'at the end';
}

# As before.
{
    my @a = 1, 2, 3; my ($i, $j) = 0, 2;
    (@a[$i], @a[$j]) = @a[$j], @a[$i];
    is-deeply @a.List, (3, 2, 1), 'a swap of two elements';
    (@a[$i + 1], @a[0, 2], $i) = 7, 8, 9, 10;
    is-deeply [@a.List, $i], [(8, 7, 9), 10], 'a list of indices';
    sub fact($n) { my @r; my @i = 0, 1; (@r[@i], my $z) = $n, ($n > 1 ?? fact($n - 1) !! 1), 0; @r[0] * @r[1] }
    is fact(5), 120, 'a recursive call on the right';
}
