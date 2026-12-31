use Test;

plan 47;

# `$!x := <value or element>`: the attribute is that value, or that container.
class A {
    has $.p is rw; has $.q; has Int $.i; has Str $!s; has Bool $!b = True; has $!d = 7;
    method val($v)      { $!p := $v; self }
    method val-then($v) { $!p := $v; $!p = 9 }
    method assign($v)   { $!p = $v; self }
    method lit          { $!p := 5; self }
    method type         { $!p := Str; self }
    method read         { $!p }
    method elem(%h)     { $!q := %h<k>; self }
    method pos(@a, $i)  { $!q := @a[$i]; self }
    method setq($v)     { $!q = $v; $!q }
    method q            { $!q }
    method int($v)      { $!i := $v; self }
    method int-elem(%h) { $!i := %h<k>; self }
    method two($a, $b)  { $!p := $a; $!q := $b; ($!p, $!q) }
    method twice($a, $b) { $!p := $a; my $was = $!p; $!p := $b; ($was, $!p) }
    method loop(@l)     { my @r; for @l -> $v { $!p := $v; @r.push($!p) }; @r }
    method clos($v)     { $!p := $v; my &c = { $!p }; c() }
    method clos-set($v) { $!p := $v; my &c = { $!p = 3 }; c() }
    method captured($v) { my &c = { $v }; $!p := $v; c() ~ $!p }
    method list($v)     { $!p := $v; $!p.elems }
    method default($v)  { $!d := $v; $!d }
    method over($v)     { my &c = { $!p }; my @r = c(); $!p := $v; @r.push(c()); @r }
    method again($v)    { my $w = $!p.VAR.^name; $!p := $v; $!p }
    method raw(\v)      { $!p := v; self }
}

for 1..3 {
    is A.new.val(3).p, 3, "a parameter ($_)";
    dies-ok { A.new.val-then(3) }, "refuses assignment in the method ($_)";
    dies-ok { A.new.val(3).assign(4) }, "and in another ($_)";
}
is A.new.lit.read, 5, 'a literal';
dies-ok { A.new.lit.assign(4) }, 'a literal refuses assignment';
is-deeply A.new.type.read, Str, 'a type object';

for 1..3 {
    my %h = k => 1;
    my $o = A.new.elem(%h);
    %h<k> = 2;
    is $o.q, 2, "shares the element ($_)";
    $o.setq(8);
    is %h<k>, 8, "writes the element ($_)";
}
{
    my @a = 1, 2, 3;
    my $o = A.new.pos(@a, 1);
    @a[1] = 'x';
    is $o.q, 'x', 'an array element';
    my @o = (^3).map: { A.new.pos(@a, $_) };
    @a[2] = 'y';
    is @o.map(*.q).join(','), '1,x,y', 'an element each';
}
{
    my $o = A.new;
    my %h = k => 1;
    $o.elem(%h).val(4);
    $o.elem(my %g = k => 6);
    is "$o.q() $o.p()", '6 4', 'a second bind lets go of the first container';
    is %h<k>, 1, 'which keeps its value';
}
throws-like { A.new.int('a') }, X::TypeCheck, 'a typed attribute refuses';
is A.new.int(4).i, 4, 'a typed attribute takes its type';
is A.new.two(1, 2), (1, 2), 'two attributes';
is A.new.twice(1, 2), (1, 2), 'the same twice';
is A.new.loop([1, 2, 3]), [1, 2, 3], 'in a loop';
is A.new.clos(4), 4, 'read by a closure';
dies-ok { A.new.clos-set(4) }, 'not assigned by a closure';
is A.new.captured(4), '44', 'a parameter a closure captured';
is A.new.list((1, 2, 3)), 3, 'a list stays a list';
is A.new.default(1), 1, 'over a default';
{
    my $o = A.new.val(3);
    my $c = $o.clone;
    is $c.p, 3, 'a clone has the value';
    dies-ok { $c.assign(1) }, 'and no container';
    dies-ok { $o.p = 5 }, 'nor has an rw accessor one to give';
}
{
    my $x = 1;
    my $o = A.new.raw($x);
    $x = 2;
    is $o.p, 2, 'a raw parameter hands over the variable';
}
{
    class B { has $.v = 5; has $.w; submethod BUILD(:$v) { $!v := $v }; submethod TWEAK { $!w := $!v } }
    my @b = (1..3).map: { B.new(v => $_) };
    is @b.map(*.v).join, '123', 'bound in BUILD, the default stays away';
    is @b.map(*.w).join, '123', 'bound to another attribute in TWEAK';
}
{
    role R { has $.r; method br($v) { $!r := $v; self } }
    class C does R { }
    is (1..3).map({ C.new.br($_).r }).join, '123', 'of a role';
    my $m = 5 but R;
    is $m.br(6).r, 6, 'mixed in';
}
{
    class P is Proxy {
        has $.a; has $!b;
        method !set(%h) is raw { $!a := %h<a>; $!b := %h<b>; self }
        method b { $!b }
        method new(:$FETCH, :$STORE, *%h) is raw { callwith(:$FETCH, :$STORE).VAR!set(%h) }
    }
    my @r;
    for 1..3 -> $n {
        my $p := P.new(FETCH => { $n * 10 }, STORE => -> $, $ { }, a => $n, b => "b$n");
        @r.push: "$p $p.VAR.a() $p.VAR.b()";
    }
    is @r.join(' '), '10 1 b1 20 2 b2 30 3 b3', 'of a Proxy subclass';
}

{
    my $o = A.new;
    is (1..4).map({ $o.val($_).p }).join, '1234', 'one object bound again and again';
    dies-ok { $o.assign(1) }, 'and still without a container';
    my %h = k => 'e';
    is $o.elem(%h).q, 'e', 'an element';
    my %g = k => 'f';
    $o.elem(%g).setq('F');
    is "%h<k> %g<k>", 'e F', 'then another one, the first is left alone';
    is $o.over(9), (4, 9), 'a closure from before the bind sees it';
    is $o.again(10), 10, 'over a container that was looked at';
}
