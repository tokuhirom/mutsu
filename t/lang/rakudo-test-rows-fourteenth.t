use v6;
use Test;

# Rows of rakudo's own tests (#25185).

plan 14;

# A constant of a native type is a native value.
{
    multi foo(int) { 'native' }
    my int constant PICK = 5;
    is foo(PICK), 'native', 'a native constant takes a lone int candidate';
    sub inner { foo(PICK) }
    is inner(), 'native', '... also from a routine';
}
{
    multi foo(num) { 'native' }
    my num constant PICK = 5e0;
    is foo(PICK), 'native', 'a num constant takes a lone num candidate';
}
{
    multi foo(str) { 'native' }
    my str constant PICK = 'x';
    is foo(PICK), 'native', 'a str constant takes a lone str candidate';
}

# A statement phaser's `state` belongs to the loop body.
{
    my @r;
    my $i = 0;
    while $i++ < 3 { POST @r.push: (state $n = 10)++ }
    is-deeply @r, [10, 11, 12], 'state in a POST statement of a while';
}
{
    my @r;
    for ^3 { POST @r.push: (state $n = 10)++ }
    is-deeply @r, [10, 11, 12], 'state in a POST statement of a for';
}
{
    my @r;
    for ^3 { POST { state $n = 10; @r.push: $n++ } }
    is-deeply @r, [10, 10, 10], 'the block of a POST starts its state afresh';
}

# The match handles the Failure that `.Numeric` answers.
{
    my class NF { has $.failure; method Numeric { $!failure = Failure.new("x") } }
    for 42, 42e0 -> $matcher {
        my $n = NF.new;
        nok $n ~~ $matcher, "a failed .Numeric does not match $matcher.^name()";
        ok $n.failure.handled, '... and its Failure is handled';
    }
}

# The type object Slip is taken out of its variable.
{
    my Slip $al;
    my $r := (1..3).map({ $_ == 2 ?? $al !! $_ }).List;
    $r.elems;
    $al = slip(9);
    is-deeply $r, (1, Slip, 3), '.map keeps no variable that holds Slip';
}
{
    my Slip $al;
    my $r := (1..3).map(-> $x { $x == 2 ?? $al !! $x });
    $r.elems;
    $al = slip(9);
    is-deeply $r.List, (1, Slip, 3), '... nor with a parameter';
}
{
    my Slip $al;
    my $r := (1..3).flatmap({ $_ == 2 ?? $al !! $_ }).List;
    $r.elems;
    $al = slip(9);
    is-deeply $r, (1, Slip, 3), '... nor does .flatmap';
}
