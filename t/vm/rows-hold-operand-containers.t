use Test;

# The rows of Z, X, zip, cross and roundrobin are Lists, so they hold the
# containers of their operands' items, and so does a comma list of a variable
# that holds a list or a hash.

plan 34;

{
    my ($x, $y) = 1, 2;
    for $x Z $y { .[0] = 9 }
    is $x, 9, 'Z of variables';
    for $x X $y { .[1] = 8 }
    is $y, 8, 'X';
    for zip($x, $y) { .[0] = 7 }
    is $x, 7, 'zip';
    for cross($x, $y) { .[0] = 6 }
    is $x, 6, 'cross';
    for roundrobin($x, $y) { .[0] = 5 }
    is $x, 5, 'roundrobin';
    for $x Z $y Z 3 { .[1] = 4 }
    is $y, 4, 'a chain of Z';
}
{
    my ($x, $y) = [1, 2], [3, 4];
    is ($x Z $y).elems, 1, 'a variable is one item';
    for $x Z $y { .[0] = 9 }
    is $x, 9, 'whose container the row holds';
}
{
    my $x = 1;
    my @r = $x Z 5;
    $x = 2;
    is-deeply @r[0].List, (2, 5), 'a stored row follows the variable';
}
{
    my Int $x = 1;
    for $x Z 2 { throws-like { .[0] = 'a' }, X::TypeCheck::Assignment, 'the type of the variable is kept' }
}
{
    my @a = [1, 2], [3, 4];
    for @a[0] Z @a[1] { .[0] = 9 }
    is-deeply @a, [9, [3, 4]], 'elements in Z';
    for zip(@a[0], @a[1]) { .[1] = 8 }
    is-deeply @a, [9, 8], 'and in zip';
    for cross(@a[0], @a[1]) { .[1] = 7 }
    is-deeply @a, [9, 7], 'and in cross';
}
{
    my %h = a => 1, b => 2;
    for %h<a> Z 5 { .[0]++ }
    is-deeply %h, { a => 2, b => 2 }, 'a hash element';
    for %h<a b> X 1 { .[0]++ }
    is-deeply %h, { a => 3, b => 3 }, 'a slice';
}
{
    my @a;
    is (@a[5] Z 1).elems, 1, 'a missing element';
    is @a.elems, 0, 'is not created';
}
{
    my @a = 1, 2;
    for cross(@a, (5,)) { .[0]++ }
    is-deeply @a, [2, 3], 'cross of an array';
    for roundrobin(@a, (5,)) { .[0]++ }
    is-deeply @a, [3, 4], 'roundrobin of one';
    for @a[0, 1] X 5 { .[0]++ }
    is-deeply @a, [4, 5], 'X of a slice';
    is-deeply roundrobin(@a, (6, 7), :slip).List, (4, 6, 5, 7), 'roundrobin :slip';
}
{
    my @a = [1, 2], [3, 4];
    for zip(@a) { .[0] = 9 }
    is-deeply @a, [9, [3, 4]], 'zip of one array of items';
    for roundrobin(@a) { .[1] = 8 }
    is-deeply @a, [9, 8], 'roundrobin of one';
    my @d;
    @d[0] := (1, 2);
    @d[1] := (3, 4);
    is-deeply zip(@d).List, ((1, 3), (2, 4)), 'an element bound to a list is a column';
}
{
    my $x := (1, 2);
    is-deeply ($x Z 5, 6).List, ((1, 5), (2, 6)), 'a variable bound to a list is a column';
    is-deeply zip($x, (5, 6)).List, ((1, 5), (2, 6)), 'in zip too';
    is-deeply cross($x, (5,)).List, ((1, 5), (2, 5)), 'and in cross';
    my $set = set(1);
    is ($set Z 5, 6).elems, 1, 'a Set in a variable is one item';
}

# A comma list.
{
    my $x = [1, 2];
    my $l = ($x, 3);
    $l[0] = 9;
    is $x, 9, 'a list holds the container of a variable with an array';
    $x = { a => 1 };
    is $l[0]<a>, 1, 'and sees what is stored there later';
    $l[0] = 5;
    is $x, 5, 'a hash';
}
{
    my $x = [1, 2];
    is ($x, 3).flat.elems, 2, 'the array stays one item';
    my @a = $x, 3;
    $x = 5;
    is-deeply @a, [[1, 2], 3], 'an array copies the values';
    my $b := [1, 2];
    is ($b, 3).flat.elems, 3, 'a variable bound to an array gives its elements';
}
