use Test;

# The block of a `for`, `given`, `if` or `while` that reads `@_` takes `*@_`
# of its own, filled with what the statement passes to the block.

plan 26;

{
    my @seen;
    for 1, 2, 3 { @seen.push: @_.List }
    is-deeply @seen, [(1,), (2,), (3,)], 'a for block gets its element';
}
{
    my @x = [1, 2], [3];
    my @n;
    for @x { @n.push: @_.elems }
    is-deeply @n, [1, 1], 'an element in a container stays whole';
    @n = ();
    for (1, 2), (3, 4, 5) { @n.push: @_.elems }
    is-deeply @n, [2, 3], 'the elements of a List are flattened';
}
{
    my @r;
    given 5 { @r = @_ }
    is-deeply @r, [5], 'a given block gets the topic';
    if 7 { @r = @_ }
    is-deeply @r, [7], 'an if block gets the condition';
    if 0 { } else { @r = @_ }
    is-deeply @r, [0], 'an else block gets the last condition';
}
{
    sub f { my @o = @_.List; for 1, 2 { @o.push: @_.elems }; @o }
    is-deeply f(7, 8, 9), [7, 8, 9, 3, 3], 'a block after a read of the @_ of the routine reads that one';
    sub g { my @o; for 1, 2 { @o.push: @_.List }; @o }
    dies-ok { &g.(7) }, 'a routine whose blocks alone read @_ takes no argument';
    is-deeply g(), [(1,), (2,)], 'and its blocks have their own';
}
{
    sub f { await start @_.elems }
    is f(1, 2, 3), 3, 'start without a block reads the @_ of the routine';
    sub g { try @_.elems }
    is g(1, 2, 3), 3, 'so does try without a block';
}

# A lone slurpy parameter of a `for` block.
{
    my @x = [1, 2], [3];
    my @o;
    for @x -> *@a { @o.push: @a.raku }
    is @o.join('|'), '[[1, 2],]|[[3],]', '*@a keeps an element of an Array whole';
    @o = ();
    for @x -> **@a { @o.push: @a.raku }
    is @o.join('|'), '[[1, 2],]|[[3],]', '**@a too';
    @o = ();
    for @x -> +@a { @o.push: @a.raku }
    is @o.join('|'), '[[1, 2],]|[[3],]', '+@a too';
    @o = ();
    for (1, 2), (3, 4) -> *@a { @o.push: @a.raku }
    is @o.join('|'), '[1, 2]|[3, 4]', '*@a flattens an element of a List';
    @o = ();
    for (1, 2), (3, 4) -> **@a { @o.push: @a.raku }
    is @o.join('|'), '[(1, 2),]|[(3, 4),]', '**@a does not';
    @o = ();
    for (1, (2, 3)), 5 -> +@a { @o.push: @a.raku }
    is @o.join('|'), '[1, (2, 3)]|[5]', '+@a opens one level';
    @o = ();
    for (1, (2, 3)), 5 -> *@a { @o.push: @a.raku }
    is @o.join('|'), '[1, 2, 3]|[5]', '*@a opens all of them';
    @o = ();
    for 1..3 -> *@a { @o.push: @a.raku }
    is @o.join('|'), '[1]|[2]|[3]', '*@a over a range';
    @o = ();
    for 1, 2 -> |c { @o.push: c.raku }
    is @o.join('|'), '\(1)|\(2)', 'a capture parameter';
    my $x = [1, 2];
    @o = ();
    for $x -> *@a { @o.push: @a.raku }
    is @o.join('|'), '[[1, 2],]', 'an Array in a scalar is one element';
}
{
    my @a = 1, 2, 3;
    for @a -> *@s { @s[0]++ }
    is-deeply @a, [1, 2, 3], 'a slurpy holds copies';
    my @r = do for 1, 2 -> *@s { @s.elems };
    is-deeply @r, [1, 1], 'do for';
    my @l;
    for (1..*) -> *@s { @l.push: @s[0]; last if @s[0] > 2 }
    is-deeply @l, [1, 2, 3], 'over an endless range';
}
{
    my @o;
    for 1, 2 { @_.push: 9; @o.push: @_.List }
    is-deeply @o, [(1, 9), (2, 9)], 'the @_ of a block is an Array of its own';
    my $i = 2;
    my @w;
    while $i-- { @w.push: @_.List }
    is-deeply @w, [(2,), (1,)], 'a while block gets the condition';
}
