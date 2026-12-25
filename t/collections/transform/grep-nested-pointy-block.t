use Test;

# A `.grep` with a pointy block leaves the array it reads alone, also inside
# another `.grep` (#23722).

plan 14;

{
    my @m = 1, 2, 3;
    is-deeply (7, 8).grep({ @m.grep(-> $x { $x > 1 }).elems }).List, (7, 8), 'the outer answer';
    is-deeply @m, [1, 2, 3], 'the array is as it was';
}
{
    my @m = <a b e>;
    sub f() { @m.grep(-> $m { $m eq 'e' }).List }
    is-deeply (1,).grep({ f() }).List, (1,), 'the inner one in a sub';
    is-deeply f(), ('e',), 'which still answers right';
    is-deeply @m, ['a', 'b', 'e'], 'and changed nothing';
}
{
    my @m = 1, 2, 3;
    my @k = 1, 2;
    is-deeply @m.grep({ @k.grep(-> $x { $_ > $x }).elems }).List, (2, 3), 'the inner block reads the outer topic';
    is-deeply @k, [1, 2], 'the inner array is as it was';
    is-deeply @m.grep({ $_++; @k.grep(-> $x { True }).elems }).List, (2, 3, 4), 'the outer block changes its topic';
    is-deeply @m, [2, 3, 4], 'which writes to the outer array';
    is-deeply @k, [1, 2], 'and not to the inner one';
}
{
    my @m = 1, 2, 3;
    (7,).grep({ @m.grep(-> $x is rw { $x++; True }).elems }).eager;
    is-deeply @m, [2, 3, 4], 'an is rw parameter writes to its array';
    my @k = 1, 2;
    @k.grep(-> $x { when 2 { True }; default { False } }).eager given 2;
    (7,).grep({ @k.grep(-> $x { given $x { when 2 { True }; default { False } } }).elems }).eager;
    is-deeply @k, [1, 2], 'a when in the inner block';
}
{
    my @m = 1, 2, 3;
    is-deeply (7,).grep({ @m.grep({ $_++; True }).elems }).List, (7,), 'an inner block with a topic';
    is-deeply @m, [2, 3, 4], 'writes to its array';
}
