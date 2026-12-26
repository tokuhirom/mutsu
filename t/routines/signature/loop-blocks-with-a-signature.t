use Test;

# A block whose signature needs the binder (a type, a `where`, `is copy`, a
# destructured element, `|c`) runs light in .map and .grep, also over elements
# an earlier .grep shared with its result.

plan 29;

my $k = 2;
my @i = 1..6;

for <fresh shared> -> $state {
    is-deeply @i.grep(-> Int $a { $a %% $k }).List, (2, 4, 6), "$state: a type";
    is-deeply @i.grep(-> $a where * > 0 { $a %% $k }).List, (2, 4, 6), "$state: a where clause";
    is-deeply @i.grep(-> |c { c[0] %% $k }).List, (2, 4, 6), "$state: a capture";
    is-deeply @i.map(-> Int $a { $a + $k }).List, (3, 4, 5, 6, 7, 8), "$state: map";
    my @p = [1, 2], [3, 4];
    @p.grep(*.elems).elems if $state eq 'shared';
    is @p.grep(-> ($a, $b) { $b > $k }).elems, 1, "$state: a destructured element";
    is-deeply @p.map(-> ($a, $b) { $a * $b + $k }).List, (4, 14), "$state: map of one";
}

{
    my @c = 1..4;
    @c.grep(* > 0).elems;
    is-deeply @c.grep(-> $a is copy { $a++; $a %% $k }).List, (1, 3), 'is copy';
    is-deeply @c, [1, 2, 3, 4], '... leaves the elements alone';
}

{
    my @a = 1..6;
    $_ *= 10 for @a.grep(-> Int $a { $a %% $k });
    is-deeply @a, [1, 20, 3, 40, 5, 60], 'the matches are the elements themselves';
    $_ += 1 for @a.grep(-> Int $a { $a > 10 });
    is-deeply @a, [1, 21, 3, 41, 5, 61], '... also the second time';
}

{
    my @a = 1, 2, 'x', 4;
    throws-like { @a.grep(-> Int $a { $a %% $k }).List.elems }, X::TypeCheck::Binding::Parameter,
        'an element of another type dies';
    my @seen;
    try @a.map(-> Int $a { @seen.push($a); $a + $k }).List.elems;
    is-deeply @seen, [1, 2], '... after the elements before it';
}

{
    my @a = 1, 2, [3, 4], 5;
    is-deeply @a.map(-> Any $a { $a.elems + $k }).List, (3, 3, 4, 3), 'an aggregate among scalars';
    is-deeply @a.grep(-> Any $a { $a.elems == 1 }).List, (1, 2, 5), '... in a grep';
    my @b = [1, 2], [3];
    @b.grep(*.elems).elems;
    is-deeply @b.map(-> Any $a { my @x = $a; @x.elems }).List, (1, 1), 'an element stays an item';
}

{
    my $n = 0;
    is-deeply @i.grep(-> Int $a { $n++; $a %% $k }).head(2).List, (2, 4), 'head of a grep';
    is $n, 4, '... tests only the elements it needs';
    my @a = 1, 3, 5, [6, 7], 8, 10;
    is-deeply @a.grep(-> Any $a { $a.elems == 1 && $a %% $k }).head(1).List, (8,),
        'head past an element the light call leaves to the loop';
}

is-deeply @i.grep(-> Int $a { last if $a > 4; $a %% $k }).List, (2, 4), 'last';
is-deeply @i.grep(-> Int $a { next if $a == 2; $a %% $k }).List, (4, 6), 'next';
is-deeply @i.map(-> Int $a, Int $b { $a * $b + $k }).List, (4, 14, 32), 'two typed parameters';

{
    my @a = 1..3;
    is-deeply @a.map(-> Int $a is rw { $a += $k }).eager.List, (3, 4, 5), 'is rw';
    is-deeply @a, [3, 4, 5], '... writes the elements';
}
