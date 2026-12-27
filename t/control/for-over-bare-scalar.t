use Test;

# `for $p` over a `$p` that holds an Array without a Scalar of its own
# (`Positional $p`, `my $p := @a`) hands out the Array's elements (#25028).
plan 19;

{
    my sub f(Positional $p) { for $p <-> $x { $x++ } }
    my @a = 1, 2, 3;
    f(@a);
    is-deeply @a, [2, 3, 4], 'Positional $p, <-> $x';
    throws-like { f((1, 2)) }, X::Parameter::RW, '... over a List';
    my $s = [1, 2];
    f($s);
    is-deeply $s, $[2, 3], '... given a scalar';
}
{
    my sub f(Positional $p) { for $p -> $x is rw { $x++ } }
    my @a = 1, 2, 3;
    f(@a);
    is-deeply @a, [2, 3, 4], '... -> $x is rw';
}
{
    my sub f(Positional $p) { $_++ for $p }
    my @a = 1, 2, 3;
    f(@a);
    is-deeply @a, [2, 3, 4], '... the topic';
}
{
    my sub f(Positional $p) { for $p -> $x { $x++ } }
    my @a = 1, 2, 3;
    dies-ok { f(@a) }, '... -> $x is read-only';
    is-deeply @a, [1, 2, 3], '... and writes nothing';
}
{
    my @a = 1, 2, 3;
    my $p := @a;
    for $p <-> $x { $x++ }
    is-deeply @a, [2, 3, 4], 'my $p := @a, <-> $x';
    $_++ for $p;
    is-deeply @a, [3, 4, 5], '... the topic';
    for $p -> \v { v = 0 }
    is-deeply @a, [0, 0, 0], '... a sigilless parameter';
    for $p -> $x is copy { $x++ }
    is-deeply @a, [0, 0, 0], '... an is copy one';
    my &c = { for $p <-> $x { $x = 1 } };
    c;
    is-deeply @a, [1, 1, 1], '... in a closure';
    for $p { @a.push(4) if @a < 5 }
    is @a.elems, 5, '... sees what the body pushes';
}
{
    my $p := (1, 2, 3);
    dies-ok { for $p <-> $x { $x++ } }, 'a List has no element to write';
}
{
    my sub topic($p is raw) { for $p { $_ = 7 } }
    my sub param($p is raw) { for $p <-> $x { $x = 7 } }
    my @a = 1, 2;
    topic(@a);
    is-deeply @a, [7, 7], '$p is raw given an array: the topic';
    @a = 1, 2;
    param(@a);
    is-deeply @a, [7, 7], '... <-> $x';
    my $s = [1, 2];
    topic($s);
    is-deeply $s, 7, '... given a scalar, whose value is the one item';
    $s = [1, 2];
    param($s);
    is-deeply $s, 7, '... <-> $x';
}
{
    my sub f($p) { for $p <-> $x { $x++ } }
    my @a = 1, 2;
    throws-like { f(@a) }, X::Parameter::RW, 'an untyped $p is one read-only item';
}
