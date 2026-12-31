use Test;

# A closure that hands a captured variable to a parameter which may write it
# must not take the read-only mark of a calling routine's parameter of the same
# name for the variable's own (#25885).

plan 45;

sub f(\h) { h = 5 }
sub w($h is rw) { $h = 5 }
sub r($n, &c) { c(); $n }

{
    my @a = 1, 2;
    my $n := @a[0];
    is r("x", { f($n) }), "x", 'a variable bound to an element: the parameter of the caller is untouched';
    is "$n|@a[]", "5|5 2", '... and the element is written';
}
{
    my @a = 1, 2;
    my $n := @a[0];
    is r("x", { w($n) }), "x", 'the same for an `is rw` parameter';
    is @a[0], 5, '... and the element is written';
}
{
    my %h;
    my $n := %h<z>;
    r("x", { f($n) });
    is-deeply %h, {z => 5}, 'a variable bound to a missing element creates it';
}
{
    my $m = 1;
    my $n := $m;
    is r("x", { f($n) }), "x", 'a variable bound to a variable';
    is $m, 5, '... writes that one';
}
{
    my $n;
    $n := my $ = 3;
    is r("x", { f($n) }), "x", 'a variable that is bound later';
    is $n, 5, '... is written';
}
{
    my @a = 1, 2;
    for @a -> $n is rw { r("x", { f($n) }) }
    is-deeply @a, [5, 5], 'the `is rw` parameter of a loop';
    my @b = 1, 2;
    for @b <-> $n { r("x", { f($n) }) }
    is-deeply @b, [5, 5], 'the parameter of a `<->` block';
}
{
    sub copied($n is copy) { r("x", { f($n) }); $n }
    is copied(1), 5, 'an `is copy` parameter';
    sub kept { state $n = 1; r("x", { f($n) }); $n }
    is kept(), 5, 'a state variable';
    my $got;
    for 1..1 -> $n is copy { r("x", { f($n) }); $got = $n }
    is $got, 5, 'the `is copy` parameter of a loop';
}

# How the variable gets to the parameter.
{
    class F { method f(\h) { h = 5 } }
    sub infix:<foo>(\h, $) { h = 5 }
    sub postfix:<!!>(\h) { h = 5 }
    sub fwd(|c) { w(|c) }
    sub slurp(+a) { a[0] = 5 }
    sub named(:$h is raw) { $h = 5 }
    my $name = "f";
    sub written(&make, $what) {
        my @a = 1, 2;
        my $n := @a[0];
        is "{r("x", make($n))}|@a[]", "x|5 2", $what;
    }
    written -> $n is raw { -> { F.f($n) } }, 'a method';
    written -> $n is raw { -> { F."$name"($n) } }, 'a method named at run time';
    written -> $n is raw { -> { $n foo 3 } }, 'an infix operator';
    written -> $n is raw { -> { $n!! } }, 'a postfix operator';
    written -> $n is raw { -> { &f($n) } }, 'a code variable';
    written -> $n is raw { -> { $n.&f } }, '.&';
    written -> $n is raw { -> { fwd($n) } }, 'a capture';
    written -> $n is raw { -> { slurp($n, 2) } }, 'a slurpy';
    written -> $n is raw { -> { named(:h($n)) } }, 'a named parameter';
    written -> $n is raw { -> { if 1 { f($n) } } }, 'a nested block';
    written -> $n is raw { -> { r("y", { f($n) }) } }, 'a closure in a closure';
    written -> $n is raw { sub { f($n) } }, 'an anonymous sub';
}
{
    my $name = "f";
    my $n = 1;
    my &c = { F."$name"($n) };
    c();
    is $n, 5, 'a closure that calls a method named at run time writes the variable';
}

# A routine declared beside the variable.
{
    my @a = 1, 2;
    my $n := @a[0];
    sub q { f($n) }
    is r("x", &q), "x", 'a named sub';
    is @a[0], 5, '... writes the element';
}

# What is read-only stays so.
{
    my $n := 3;
    dies-ok { r("x", { f($n) }) }, 'a variable bound to a value is refused';
    is $n, 3, '... and keeps it';
    sub ro($n) { r("x", { f($n) }) }
    dies-ok { ro(3) }, 'a read-only parameter is refused';
    sub cp($n is copy, &c) { c(); $n }
    sub ro2($n) { cp("x", { w($n) }) }
    dies-ok { ro2(3) }, '... also when the parameter of the caller is writable';
    my @a = 1, 2;
    my $m := @a[0];
    sub after($m, &c) { c(); try { $m = 8 }; $m }
    is after("x", { f($m) }), "x", 'the parameter of the caller is read-only again after the call';
}

# The body of a proto.
{
    proto p(\h) { h = 5; {*} }
    multi p(Int \h) { 1 }
    my $n = 1;
    is r("x", { p($n) }), "x", 'a proto that writes its parameter leaves the parameter of the caller';
    is $n, 5, '... and writes the variable';
    proto q(\h) { h = 5; {*} }
    multi q(Int \h) { h = 6 }
    is r("x", { q($n) }), "x", 'the same when the candidate writes it too';
    is $n, 6, '... which comes last';
    sub cp($n is copy, &c) { c(); $n }
    my $m = 1;
    is cp("x", { p($m) }), "x", 'an `is copy` parameter of the caller';
    my @a = 1, 2;
    my $k := @a[0];
    sub rk($k, &c) { c(); $k }
    is rk("x", { p($k) }), "x", 'a variable bound to an element';
    is @a[0], 5, '... whose element is written';
}

# `&f(...)` of a routine that a block declares.
{
    sub single(\h) { h = 5 }
    multi family(Int \h) { h = 6 }
    multi family(Str \h) { h = 7 }
    my $n = 1;
    is r("x", { &single($n) }), "x", 'the code variable of a sub of the block';
    is $n, 5, '... writes the variable';
    is r("x", { &family($n) }), "x", 'the code variable of a multi of the block';
    is $n, 6, '... writes the variable';
}
