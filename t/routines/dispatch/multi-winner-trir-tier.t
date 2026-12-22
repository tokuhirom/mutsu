use Test;

# A multi call whose winner the type keys already chose runs the winner's
# typed body (#22600). Each case calls the multi in a warm loop, so the later
# calls take that tier, and checks what the body or the caller can observe.

plan 14;

multi sub add(Int:D $a, Int:D $b) { $a + $b }
multi sub add(Num:D $a, Num:D $b) { $a * $b }
{
    my $s = 0;
    $s += add($_, 1) for ^200;
    is $s, 20100, 'Int candidate on every call of a warm loop';
    my $p = 0e0;
    $p += add($_.Num, 2e0) for ^100;
    is $p, 9900e0, 'Num candidate chosen by the argument types';
}

proto sub pr(Int:D $k, Numeric:D $x) {*}
multi sub pr(Int:D $k, Numeric:D $x) { $k * $x }
{
    my $s = 0;
    $s += pr($_, 2) for ^100;
    is $s, 9900, 'a {*} proto with one candidate';
}

proto sub us($k, $x) {*}
multi sub us(UInt:D $k, Numeric:D $x) { $k + $x }
multi sub us(Int:D $k, Numeric:D $x) { -1 }
{
    my @r = (-2 .. 2).map({ us($_, 10) }) for ^30;
    is-deeply (-2 .. 2).map({ us($_, 10) }).List, (-1, -1, 10, 11, 12),
        'a subset candidate still checks its value per call';
}

multi sub named-of(Int:D $k) { &?ROUTINE.name }
{
    my $n;
    $n = named-of($_) for ^50;
    is $n, 'named-of', '&?ROUTINE inside the winner';
}

multi sub dies-in(Int:D $k) { die "bad $k" if $k == 40; $k }
{
    my $s = 0;
    for ^50 { $s += dies-in($_); CATCH { default { $s = -$s } } }
    ok $s < 0, 'an exception from the winner reaches the caller';
}

multi sub shadow(Int:D $k) { 'outer' }
{
    my $r;
    $r = shadow($_) for ^30;
    is $r, 'outer', 'outer candidate';
    {
        my proto sub shadow(|) {*}
        my multi sub shadow(Int:D $k) { 'inner' }
        my $i;
        $i = shadow($_) for ^30;
        is $i, 'inner', 'an inner-scope multi shadows the warm outer one';
    }
    $r = shadow(1);
    is $r, 'outer', 'the outer one again after the block';
}

multi sub wrapped(Int:D $k) { $k }
{
    my $s = 0;
    $s += wrapped($_) for ^30;
    &wrapped.wrap(-> |c { 1000 + c[0] });
    is wrapped(5), 1005, 'a wrap after the loop warmed the winner';
}

multi sub later(Int:D $k) { $k * 2 }
{
    my $s = 0;
    $s += later($_) for ^30;
    is $s, 870, 'before EVAL';
    # The redispatch keyword is spelled apart, so nothing in this file names
    # it until the EVAL compiles it.
    my $kw = 'call' ~ 'same';
    is EVAL("multi sub lr(Int:D \$k) \{ 'int:' ~ $kw \}; multi sub lr(Any \$k) \{ 'any' \}; lr(3)"),
        'int:any', 'a redispatching winner compiled at run time';
    $s = 0;
    $s += later($_) for ^30;
    is $s, 870, 'the plain multi after that';
}

multi sub stash-line(Int:D $k) { callframe(0).line }
{
    my $l;
    $l = stash-line($_) for ^30;
    ok $l > 0, 'callframe inside the winner';
}

done-testing;
