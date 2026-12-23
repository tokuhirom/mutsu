use Test;

# `|@a` slips the array's own element containers (#23155).

plan 45;

{
    my @a = 1, 2;
    for |@a { $_++ }
    is-deeply @a, [2, 3], 'the topic of `for |@a` writes the array';
    for |@a -> $x is rw { $x++ }
    is-deeply @a, [3, 4], 'so does an `is rw` parameter';
    for |@a <-> $x { $x++ }
    is-deeply @a, [4, 5], 'and `<->`';
    .++ for |@a;
    is-deeply @a, [5, 6], 'and a statement modifier';
    for @a.Slip { $_++ }
    is-deeply @a, [6, 7], '.Slip';
    for slip(@a) { $_++ }
    is-deeply @a, [7, 8], 'slip()';
    for |@a -> $x is copy { $x++ }
    is-deeply @a, [7, 8], 'an `is copy` parameter leaves the array alone';
}

{
    my @a = 1, 2;
    my @b = 3, 4;
    for |@a, |@b { $_ *= 2 }
    is-deeply (@a, @b), ([2, 4], [6, 8]), 'two slips in one list';
    $_++ for (|@a,);
    is-deeply @a, [3, 5], 'a parenthesized list';
    for |@a, 9 -> $x is rw { $x = 0; last if @a[1] == 0 }
    is-deeply @a, [0, 0], 'a bare item beside the slip';
    throws-like { for |@a, 9 { $_ = 1 } }, Exception, 'which is refused itself';
    throws-like { for |@b, 9 -> $x is rw { $x = 1 } }, X::Parameter::RW, 'also as a parameter';
}

{
    my @a = 1, 2;
    (|@a).map({ $_++ }).sink;
    is-deeply @a, [2, 3], '.map over a slip';
    (|@a, 5).map({ $_++; last if $_ == 4 }).sink;
    is-deeply @a, [3, 4], '.map over a list with one';
    my @v = 1, 2;
    is (|@v)[0].VAR.^name, 'Scalar', '.VAR of a slipped element';
    is (|@v, 1)[2].VAR.^name, 'Int', 'and of the item beside it';
    my $l = (|@a, 5);
    @a[0] = 9;
    is-deeply $l, $(9, 4, 5), 'a list holds the containers';
    my @c = |@a, 5;
    @c[0] = 1;
    is-deeply @a, [9, 4], 'an array copies them';
    my @d = |@a;
    @d[0] = 1;
    is-deeply @a, [9, 4], 'also without a list';
    my $s = [|@a, 5];
    $s[0] = 1;
    is-deeply @a, [9, 4], 'and so does `[...]`';
    my @p = 1, 2, 3;
    is-deeply (|@p, @p.shift), (2, 3, 1), 'a slip before a call that changes the array';
}

{
    my @e;
    for |@e, |@e { $_++ }
    is-deeply @e, [], 'an empty array';
    throws-like { for |(1, 2) { $_++ } }, X::Multi::NoMatch, 'a slipped List has bare elements';
    throws-like { for |(1, 2) -> $x is rw { $x++ } }, X::Parameter::RW, 'also for a parameter';
}

# `>>++` steps containers only.
{
    my $l = (3, 4);
    throws-like { $l>>++ }, X::Multi::NoMatch, '>>++ refuses a List of values';
    is-deeply $l, $(3, 4), 'and leaves it alone';
    throws-like { (1..3)>>++ }, X::Multi::NoMatch, 'a Range';
    throws-like { (1, 2).map(* + 1)>>-- }, X::Multi::NoMatch, 'a Seq';
    throws-like { ([1, 2], 3)>>++ }, X::Multi::NoMatch, 'a bare item beside an array';
    my @a = 1, 2;
    my @b = 3;
    is-deeply (@a, @b)>>++, ([1, 2], [3]), 'the old values of two arrays';
    is-deeply (@a, @b), ([2, 3], [4]), 'which were stepped';
    (@a, @b)>>--;
    is-deeply (@a, @b), ([1, 2], [3]), 'and back';
    (|@a)>>++;
    is-deeply @a, [2, 3], 'a slip';
    (|@a, |@b)>>++;
    is-deeply (@a, @b), ([3, 4], [4]), 'two of them';
    my $u = 1;
    my $v = 5;
    ($u, $v)>>++;
    is-deeply ($u, $v), (2, 6), 'variables';
    my @n = [1, 2], [3];
    @n>>++;
    is-deeply @n, [[2, 3], [4]], 'nested arrays';
    my @m = [1, (2, 3)],;
    throws-like { @m>>++ }, X::Multi::NoMatch, 'a List inside an array';
    my %h = a => [1, 2], b => 3;
    %h>>++;
    is-deeply %h, %(a => [2, 3], b => 4), 'a Hash';
    @a.grep(* > 3)>>++;
    is-deeply @a, [3, 5], '.grep';
    my int @i = 1, 2;
    @i>>++;
    is @i.join(' '), '2 3', 'a native array';
    @a[0, 1]>>++;
    is-deeply @a, [4, 6], 'a slice';
}

# An array literal copies its elements, also from an Array whose elements
# were handed out as containers before.
{
    my @a = 9, 4;
    for @a.values { }
    my $one = [@a];
    $one[0] = 1;
    is-deeply @a, [9, 4], '`[@a]` copies the elements';
    my $slipped = [|@a];
    $slipped[0] = 1;
    is-deeply @a, [9, 4], '`[|@a]` too';
    my $values = [@a.values.Slip, 5];
    $values[0] = 1;
    is-deeply @a, [9, 4], 'and a Slip of its values';
    my $listed = [@a.List];
    $listed[0] = 1;
    is-deeply @a, [9, 4], 'and its List';
}
