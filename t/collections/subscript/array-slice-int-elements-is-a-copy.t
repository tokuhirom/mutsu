use Test;

# A slice of a native array is a new native array, whose elements are its own,
# except for a list of literal positions, which selects the elements one by one.

plan 21;

{
    my int @a = 3, 1, 2;
    my \r = @a[^2];
    is-deeply r, array[int].new(3, 1), 'a range slice bound to a sigilless name';
    my @b := @a[^2];
    is-deeply @b, array[int].new(3, 1), 'a range slice bound to an array';
    @b[0] = 9;
    is-deeply @a, array[int].new(3, 1, 2), 'a write to the slice leaves the array alone';
    my $i = 0;
    my $s = @a[$i, 1];
    is-deeply $s, array[int].new(3, 1), 'a slice by a list with a variable';
    my @i = 0, 1;
    is-deeply @a[@i], array[int].new(3, 1), 'a slice by an array';
    my \w = @a[0 .. *-2];
    is-deeply w, array[int].new(3, 1), 'a slice that counts from the end';
    my \u = @a[1 .. *];
    is-deeply u, array[int].new(1, 2), 'a slice without an end';
    is-deeply { @a[^2] }(), array[int].new(3, 1), 'the value of a block';
    is-deeply (a => @a[^2]).value, array[int].new(3, 1), 'the value of a pair';
}

{
    my int @a = 3, 1, 2;
    for @a[^2] { $_++ }
    is-deeply @a, array[int].new(3, 1, 2), 'for over a range slice';
    for @a[^2] <-> $x { $x++ }
    is-deeply @a, array[int].new(3, 1, 2), 'for with a writable parameter';
    $_++ for @a[*-1, 0];
    is-deeply @a, array[int].new(3, 1, 2), 'a statement modifier';
    my @i = 0, 1;
    for @a[@i] { $_++ }
    is-deeply @a, array[int].new(3, 1, 2), 'for over a slice by an array';
    @a[^2]>>++;
    is-deeply @a, array[int].new(3, 1, 2), 'a hyper increment';
    sub first-is-nine(@x) { @x[0] = 9 }
    first-is-nine(@a[^2]);
    is-deeply @a, array[int].new(3, 1, 2), 'an array parameter';
    given @a[^2] { $_[0] = 5 }
    is-deeply @a, array[int].new(3, 1, 2), 'given';
}

{
    my int @a = 3, 1, 2;
    for @a[0, 1] { $_++ }
    is-deeply @a, array[int].new(4, 2, 2), 'literal positions select the elements';
    (@a[0, 1]) = 7, 8;
    is-deeply @a, array[int].new(7, 8, 2), 'an assignment to a slice';
    @a[^2] = 5, 6;
    is-deeply @a, array[int].new(5, 6, 2), 'an assignment to a range slice';
}

{
    my str @s = <a b c>;
    for @s[1 .. *] { $_ ~= "x" }
    is-deeply @s, array[str].new("a", "b", "c"), 'a string array';
    my @o = 3, 1, 2;
    for @o[^2] { $_++ }
    is-deeply @o, [4, 2, 2], 'an ordinary array hands out its elements';
}
