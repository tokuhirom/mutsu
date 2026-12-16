# `C.new(k => $var)`: named values that are variables take the construction
# site memo (CtorKvSiteMemo::lazy_ok). Each call must still copy the value the
# variable holds at the call, and a class whose construction runs user code
# must keep the general route.
use Test;

plan 9;

class P { has $.x; has $.y }

{
    my $sum = 0;
    for ^50 { my $p = P.new(x => $_, y => $_ * 2); $sum += $p.x + $p.y }
    is $sum, 3 * (0..49).sum, 'loop topic as a named value, every iteration';
}

{
    my @keep;
    for ^5 { @keep.push: P.new(x => $_, y => 0) }
    is @keep.map(*.x).join(','), '0,1,2,3,4', 'each object keeps its own value';
}

{
    my $v = 1;
    my @o;
    for ^3 { @o.push: P.new(x => $v, y => 0); $v++ }
    is @o.map(*.x).join(','), '1,2,3', 'the value at the call, not the variable';
    $v = 99;
    is @o[0].x, 1, 'a later store to the variable does not reach the attribute';
}

{
    my @a = 1, 2;
    my @o;
    for ^2 { @o.push: P.new(x => @a, y => 0) }
    is @o[1].x.elems, 2, 'an Array value is stored as an item';
}

class T { has $.x; has $.seen; submethod TWEAK { $!seen = "tweak:$!x" } }
{
    my @o;
    for ^3 { @o.push: T.new(x => $_) }
    is @o.map(*.seen).join(','), 'tweak:0,tweak:1,tweak:2', 'TWEAK still runs';
}

class B { has $.x; submethod BUILD(:$x) { $!x = $x * 10 } }
{
    my @o;
    for ^3 { @o.push: B.new(x => $_) }
    is @o.map(*.x).join(','), '0,10,20', 'BUILD still runs';
}

class Q { has $.x; method bless(*%h) { callwith(x => %h<x> + 100) } }
{
    my @o;
    for ^3 { @o.push: Q.new(x => $_) }
    is @o.map(*.x).join(','), '100,101,102', 'a custom bless still runs';
}

class D { has Int $.x }
{
    my $bad = 'str';
    my $ok = 0;
    for ^3 { try { D.new(x => $_); $ok++ } }
    dies-ok { D.new(x => $bad) }, 'a typed attribute still checks the value';
}
