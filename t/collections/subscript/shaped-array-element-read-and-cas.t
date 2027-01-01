use Test;

# `@a[$i;$j]` read, and stored by `cas`, with integer indices in range, beside
# the shapes that only look like it.
plan 54;

for 1, 2 -> $call {
    my @a = [1, 2, 'x'], [3.5e0, True, 4.5], [5, [6, 7], Nil];
    my ($i, $j) = 1, 0;
    is @a[0;1], 2, "an integer ($call)";
    is @a[$i;$j], 3.5e0, "indices in variables ($call)";
    is @a[0;2], 'x', "a string ($call)";
    is-deeply @a[1;1], True, "a Bool ($call)";
    is @a[1;2], 4.5, "a Rat ($call)";
    is-deeply @a[2;1], $[6, 7], "a row under the last dimension ($call)";
    is @a[2;1;1], 7, "three dimensions ($call)";
    is @a[0;1;0], 2, "an index into a plain value ($call)";
    nok @a[0;5].defined, "past the end of a row ($call)";
    nok @a[7;0].defined, "past the last row ($call)";
    is @a[*-1;0], 5, "a WhateverCode ($call)";
    is @a[0;0,1].join(','), '1,2', "a slice ($call)";
    is @a["1";"1"], True, "strings as indices ($call)";
    my $x = @a[0;0];
    @a[0;0] = 9;
    is ($x, @a[0;0]), (1, 9), "the value read is no container ($call)";
}

{
    my $n = 4;
    my @a = [1, 2], [3, 4];
    @a[1;1] := $n;
    $n = 8;
    is @a[1;1], 8, 'a bound element';
    my @row = 7, 8;
    @a[0] := @row;
    @row[1] = 30;
    is @a[0;1], 30, 'a bound row';
    my $s = [[1, 2], [3, 4]];
    is $s[1;0], 3, 'an array in a scalar';
    is ((1, 2), (3, 4))[1;1], 4, 'a list of lists';
    my @l = (1, 2), (3, 4);
    is @l[1;1], 4, 'an array of lists';
}
{
    my int @n[2;2] = (1, 2), (3, 4);
    is @n[1;0], 3, 'a shaped array';
    dies-ok { @n[2;0] }, 'which knows its bounds';
    dies-ok { @n[0;0;0] }, 'and its dimensions';
}
{
    class Grid does Positional { method AT-POS(*@i) { 'at ' ~ @i.join('-') } }
    is Grid.new[1;2], 'at 1-2', 'an object with its own AT-POS';
    my @r = [1, 2], [3, 4];
    is @r[1;1], 4, 'an array beside it';
}

for 1, 2 -> $call {
    my atomicint @v[2;2];
    @v[1;1] = 5;
    my $five = 5;
    is (cas(@v[1;1], $five, 6), @v[1;1]), (5, 6), "cas swaps ($call)";
    is (cas(@v[1;1], 5, 7), @v[1;1]), (6, 6), "or leaves it ($call)";
    my @w = [1, 2], [3, 4];
    my @row := @w[1];
    is (cas(@w[1;0], 3, 30), cas(@w[1;0], 30, 31), @w[1;0]), (3, 30, 31), "an untyped array ($call)";
    is @row[1], 4, "and a name for its row ($call)";
    is (cas(@w[1;1], 4, 'x'), @w[1;1]), (4, 'x'), "takes a string ($call)";
    is (cas(@w[1;1], 'x', 3), cas(@w[1;1], 3, 2), @w[1;1]), ('x', 3, 2), "and an integer again ($call)";
    my @keep = @w[1].List;
    cas(@w[1;1], 2, 100);
    is @keep[1], 2, "a copy of the row keeps its value ($call)";
    my atomicint @t[2;2];
    @t[0;1] = 0;
    await start { for ^200 { loop { my int $o = @t[0;1]; last if cas(@t[0;1], $o, $o + 1) == $o } } } xx 4;
    is @t[0;1], 800, "four threads ($call)";
}
