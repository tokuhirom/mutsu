use v6;
use Test;

# An element that does not exist yet, bound to a variable or handed on as an
# `is rw` / `is raw` argument, is made by the first write through any of its
# references; and the parts of a sub-signature bind the elements' containers.

plan 46;

sub set5($x is rw) { $x = 5 }

{
    sub f($t is rw, @p) { set5($t{@p[0]}) }
    my %t; f(%t<r>, <a b>);
    is-deeply %t, %(r => {a => 5}), 'an element of an is rw parameter goes on as is rw';
}
{
    sub f($t is rw, @p, $v) { @p ?? f($t{@p[0]}, @p[1..*], $v) !! ($t = $v) }
    my %t; f(%t<r>, <a b>, 1); f(%t<r>, <a c>, 2);
    is-deeply %t, %(r => {a => {b => 1, c => 2}}), 'recursion over is rw';
}
{
    sub f($t is raw, @p, $v) { @p > 1 ?? f($t{@p[0]}, @p[1..*], $v) !! ($t{@p[0]} = $v) }
    my %t; f(%t, <a b c>, 5);
    is-deeply %t, %(a => {b => {c => 5}}), 'recursion over is raw from a hash';
}
{
    sub f(\t, $n) { $n ?? f(t[1], $n - 1) !! (t[1] = 5) }
    my @t; f(@t, 2);
    is @t.raku, '[Any, [Any, [Any, 5]]]', 'recursion over a sigilless parameter';
}
{
    sub f($t is rw, $n) { f($t<a>, $n - 1) if $n; $t<n> = $n }
    my %t; f(%t<q>, 2);
    is-deeply %t, %(q => {a => {a => {n => 0}, n => 1}, n => 2}),
        'a write after the recursion keeps what it made';
}
{
    sub ins($t is rw, $k) {
        if !$t { $t = %(k => $k) }
        elsif $k < $t<k> { ins($t<l>, $k) }
        else { ins($t<r>, $k) }
    }
    my $t; ins($t, $_) for 5, 3, 8, 4;
    is-deeply $t, {k => 5, l => {k => 3, r => {k => 4}}, r => {k => 8}}, 'a binary tree';
}
{
    sub h($t is raw) { $t<b> = 5; $t<c> = 6 }
    sub f($t is raw) { h($t<a>); $t<d> = 1 }
    my %t; f(%t);
    is-deeply %t, %(a => {b => 5, c => 6}, d => 1), 'parameters of one name in two routines';
}
{
    my $r;
    set5($r[($r = [1, 2]).elems]);
    is-deeply $r, [1, 2, 5], 'the index gives the variable its value';
}
{
    my $r; set5($r{$_.uc}) for <a b>;
    is-deeply $r, {A => 5, B => 5}, 'an undefined variable and a computed key';
}

# A variable bound to an element that does not exist.
{
    my %h; my $x := %h<a>;
    $x<b>.push(1); $x<c>.push(1); push $x<b>, 2;
    is-deeply %h, %(a => {b => [1, 2], c => [1]}), 'push';
    is-deeply $x, %h<a>, '... seen by the variable';
}
{
    my %h; my $x := %h<a>; $x<b><c>.unshift(1); $x = 3;
    is-deeply %h, %(a => 3), 'unshift, then an assignment';
}
{
    my %h; my $x := %h<a>; my $y := $x<z>; $y = 1; $x<w> = 2;
    is-deeply %h, %(a => {z => 1, w => 2}), 'an element of it bound to another variable';
}
{
    my %h; my $a := %h<q>; my $b := $a[1]; my $c := $b[1]; $c = 1; $b[0] = 3;
    is %h.raku, '{:q($[Any, [3, 1]])}', 'three levels of bindings';
}
{
    my %h; my $x := %h<q>; my $y := %h<q><x>; $y = 1;
    nok $x.defined, 'a binding made apart is not connected';
}
{
    my %h; my $x := %h<a>; my $y := $x<z>;
    ok !%h && !$x.defined && !$y.defined, 'binding makes nothing';
}
{
    my %h; my $x := %h<a>; my &f = { my $y := $x<b>; $y = 1 }; f();
    is-deeply %h, %(a => {b => 1}), 'in a closure';
    is-deeply $x, {b => 1}, '... seen by the variable';
}
{
    my %h; my $x := %h<a>; given $x<b> { $_ = 5 }
    is-deeply %h, %(a => {b => 5}), 'given';
}
{
    my %h; my $x := %h<a>; for $x<b c> { $_ = 5 }
    is-deeply %h, %(a => {b => 5, c => 5}), 'for over a slice';
}

# The parts of a sub-signature.
{
    sub f([$a is rw, $b is rw]) { ($a, $b) = ($b, $a) }
    my @x = 1, 2; f(@x);
    is-deeply @x, [2, 1], 'is rw';
    my $l = [1, 2]; f($l);
    is-deeply $l, [2, 1], '... of an array in a scalar';
    my ($p, $q) = 1, 2; f(($p, $q));
    is "$p $q", '2 1', '... of a list of variables';
}
{
    sub f([$b, $a is raw]) { $a = 5 }
    my @x = 1, 2; f(@x);
    is-deeply @x, [1, 5], 'is raw';
    throws-like { f((1, 2)) }, Exception, '... of a value';
}
{
    sub f([\a, $b]) { a = 5 }
    my @x = 1, 2; f(@x);
    is-deeply @x, [5, 2], 'sigilless';
    throws-like { f((1, 2)) }, Exception, '... of a value';
}
{
    sub f([$a is rw]) { $a = 5 }
    throws-like { f((1,)) }, X::Parameter::RW, 'is rw refuses a value';
}
{
    sub f([$a is rw, [$b is rw, $c]]) { $b = 5 }
    my @x = 1, [2, 3]; f(@x);
    is-deeply @x, [1, [5, 3]], 'nested';
}
{
    sub f([$a, *@r is raw]) { @r[0] = 5 }
    my @x = 1, 2, 3; f(@x);
    is-deeply @x, [1, 5, 3], 'a raw slurpy part';
}
{
    sub f([$a is rw, $b]) { $a = 'x' }
    my Int @x = 1, 2;
    throws-like { f(@x) }, X::TypeCheck::Assignment, 'the element type is checked';
    is-deeply @x.List, (1, 2), '... and the array keeps its value';
}
{
    sub f(% (:$k is raw)) { $k = 5 }
    my %h = k => 1; f(%h);
    is-deeply %h, %(k => 5), 'a named part';
}
{
    class C { method m([$a is rw, $b]) { $a = 5 } }
    my @x = 1, 2; C.m(@x);
    is-deeply @x, [5, 2], 'a method';
    my &g = -> [$h is rw, *@t] { $h = 9; @t.elems };
    is g(@x), 1, 'a pointy block';
    is-deeply @x, [9, 2], '... writes too';
    my @y = [1, 2], [3, 4];
    @y.map(-> [$a is rw, $b] { $a = $b });
    is-deeply @y, [[2, 2], [4, 4]], '.map';
}
{
    multi f([$a is rw, $b]) { $a = 5 }
    multi f([$a is rw]) { $a = 6 }
    my @x = 1, 2; f(@x); my @y = 1; f(@y);
    is-deeply (@x, @y), ([5, 2], [6]), 'multi';
}
{
    sub f([$a is raw, $b], @x) { @x[0] = 9; $a }
    my @x = 1, 2;
    is f(@x, @x), 9, 'a raw part sees a later write';
    sub g([$a, $b], @x) { @x[0] = 7; $a }
    is g(@x, @x), 9, 'a plain part does not';
}

# The message names the value by its gist.
{
    sub f($t is rw) { }
    my %t = a => 1; my @t;
    try f(%t);
    ok $!.message.contains("but got '\{a => 1}' (Hash)"), 'the refused hash in the message';
    try f(@t);
    ok $!.message.contains("but got '[]' (Array)"), 'the refused array in the message';
    is-deeply $!.got, [], '.got';
}

{
    sub at-pos(\S) is raw { S.AT-POS(1) }
    my %h;
    at-pos(%h<x>) = 3;
    is-deeply %h, {x => [Any, 3]}, '.AT-POS on a sigilless parameter';
    sub at-both(\S) is raw { S.AT-KEY('y').AT-POS(0) }
    my @a;
    at-both(@a[1]) = 3;
    is-deeply @a, [Any, {y => [3]}], '.AT-KEY and .AT-POS one after the other';
    my %r;
    at-pos(%r<x>).defined;
    is-deeply %r, {}, 'a read through them creates nothing';
}
