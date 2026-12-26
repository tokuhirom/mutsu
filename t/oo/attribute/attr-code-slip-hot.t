use v6;
use Test;

# `&!f(|@args)` in a method called often enough to run compiled: the slip,
# the callee's binding, its errors and what it does to the caller's array.

plan 26;

class Eval {
    has &.f is rw;
    has $.v;
    has $.calls = 0;
    method slurpy(*@a)     { $!v = &!f(|@a); $!v }
    method listed(@a)      { $!v = &!f(|@a); $!v }
    method tried(@a)       { try { $!v = &!f(|@a) }; $!.defined ?? 'died' !! $!v }
    method after($n, @a)   { &!f($n, |@a) }
    method before($n, @a)  { &!f(|@a, $n) }
    method counted(@a)     { $!calls = $!calls + 1; my $r = &!f(|@a); $r + $!calls * 1000 }
    method scalar($a)      { &!f(|$a) }
}

sub hot(&code, $times = 400) {
    my $last;
    $last = code() for ^$times;
    $last;
}

my $e = Eval.new(f => -> $x, $y { $x * 10 + $y });
my @p = 3, 4;
is hot({ $e.slurpy(3, 4) }), 34, 'slurpy, small closure';
is hot({ $e.listed(@p) }), 34, 'array parameter, small closure';
is hot({ $e.tried(@p) }), 34, 'inside try';
is hot({ $e.after(3, [4]) }), 34, 'a value before the slip';
is hot({ $e.before(4, [3]) }), 34, 'a value after the slip';
is hot({ $e.scalar($(3, 4)) }), 34, 'a list held in a scalar';
is hot({ $e.scalar(3..4) }), 34, 'a Range';
is hot({ $e.scalar((3, 4).map(* + 0)) }), 34, 'a Seq';
is $e.v, 34, 'the attribute holds the result';

{
    my $c = Eval.new(f => -> $x, $y { $x * 10 + $y });
    is hot({ $c.counted(@p) }, 500), 500034, 'a store before the call happens once per call';
}

# Wrong number of arguments, after the method became hot.
dies-ok { $e.listed([1, 2, 3]) }, 'one argument too many';
dies-ok { $e.listed([1]) }, 'one too few';
is $e.tried([1]), 'died', 'try catches it';
is $e.listed(@p), 34, 'and the next call is fine';

# Callees that are not small closures.
$e.f = -> *@all { @all.elems ~ ':' ~ @all.join(',') };
is hot({ $e.listed([1, 2, 3]) }), '3:1,2,3', 'slurpy callee';
is $e.listed([]), '0:', 'an empty array';
$e.f = sub ($x, $y = 7) { "$x-$y" };
is hot({ $e.listed([1]) }), '1-7', 'an optional parameter';

# Pairs in the array stay positional.
$e.f = -> $x, :$n = 'none' { $x.^name ~ ' ' ~ $n };
is hot({ $e.listed([:n(1),]) }), 'Pair none', 'a Pair element is an argument';
$e.f = -> $x = 'none', :$n = 'none' { "$x $n" };
is hot({ $e.scalar(%(n => 5)) }), 'none 5', 'a Hash gives named arguments';

# A callee that binds the elements' containers.
{
    my @n = 1, 2;
    $e.f = -> $x is rw, $y { $x = $x + $y };
    hot({ $e.listed(@n) });
    is-deeply @n, [801, 2], 'an `is rw` parameter changes the element';
    $e.f = -> \x, $y { x = 0 };
    hot({ $e.listed(@n) });
    is-deeply @n, [0, 2], 'so does a raw one';
    $e.f = -> $x is copy, $y { $x = 5; $x + $y };
    is hot({ $e.listed(@n) }), 7, 'an `is copy` one has its own';
    is-deeply @n, [0, 2], 'and leaves the array alone';
}

# The attribute changes between calls of one site.
{
    my $t = 0;
    for ^600 -> $i {
        $e.f = $i %% 2 ?? -> $x, $y { $x + $y } !! -> $x, $y { $x - $y };
        $t += $e.listed(@p);
    }
    is $t, 300 * 7 - 300, 'each call uses the closure of the moment';
}

# Two receivers, and an array that changes length.
{
    my $o = Eval.new(f => -> *@a { @a.sum });
    is hot({ $o.listed([1 .. 4]) + $o.listed([1 .. 3]) }), 16, 'lengths differ from call to call';
    my $q = Eval.new(f => -> $x, $y { $x ~ $y });
    is hot({ $q.listed(<a b>) ~ $o.listed([2, 3]) }), 'ab5', 'two receivers at one site';
}
