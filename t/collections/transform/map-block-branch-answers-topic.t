use Test;

plan 22;

# A `.map` block whose last branch is `$_` itself hands out the element's
# container. An element for which the other branch ran gets the computed value,
# and the array keeps what it held.

my $k = 7;

{
    my @i = 1, 2, 3;
    is @i.map({ $_ > 1 ?? $_ + $k !! $_ }).eager.gist, '(1 9 10)', 'ternary over a captured variable';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

{
    my @i = 1, 2, 3;
    is @i.map({ $_ > 1 ?? $_ + 7 !! $_ }).eager.gist, '(1 9 10)', 'ternary without one';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

{
    my @i = 1, 2, 3;
    my @r = @i.map({ if $_ > 2 { $k } else { $_ } });
    is @r.gist, '[1 2 7]', 'if/else';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

{
    my &f = { if $_ > 2 { 5 } else { $_ } };
    my @i = 1, 2, 3;
    my @r = @i.map(&f);
    @r = @i.map(&f);
    is @r.gist, '[1 2 5]', 'a block called by two maps';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

{
    my $n = 0;
    my @i = 1, 2, 3;
    is @i.map({ $n++; $_ > 1 ?? $_ + 1 !! $_ }).eager.gist, '(1 3 4)', 'a block that writes a variable';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
    is $n, 3, '... and has written it';
}

{
    my @i = 1, 2, 3;
    is @i.map({ my $y = $_ + 1; $_ > 1 ?? $y !! $_ }).eager.gist, '(1 3 4)', 'a block with a variable of its own';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

{
    my @i = 1 .. 20;
    is @i.map({ $_ %% 2 ?? $_ + $k !! $_ }).eager[^4].gist, '(1 9 3 11)', 'a longer array';
    is @i.gist, (1 .. 20).Array.gist, '... is left alone';
}

{
    my @i = 1, 2, 3;
    is @i.grep({ $_ > 1 ?? $_ + $k !! $_ }).eager.gist, '(1 2 3)', 'grep';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

{
    my @i = 1, 2, 3;
    my $r = @i.first({ $_ > 1 ?? $_ + $k !! $_ });
    is $r, 1, 'first';
    is @i.gist, '[1 2 3]', '... leaves the array alone';
}

# The branch that ends in `$_` still hands out the element.
{
    my @i = 1, 2, 3;
    my $r := @i.map({ $_ > 1 ?? $_ + $k !! $_ }).eager;
    $r[0] = 50;
    is @i.gist, '[50 2 3]', 'a store to an answered element reaches the array';
    dies-ok { $r[1] = 50 }, 'a computed value is no container';
    is @i.gist, '[50 2 3]', '... and the array keeps its element';
}
