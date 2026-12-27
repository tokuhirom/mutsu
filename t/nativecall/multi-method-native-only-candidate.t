use v6;
use Test;

# A multi method with a native parameter takes a native argument only (#25088).
# Every expected value is rakudo's.

plan 40;

class A {
    has int $.n = 3;
    multi method i(int $x) { "i$x" }
    multi method f(num $x) { "f$x" }
    multi method s(str $x) { "s$x" }
    multi method two(int $a, int $b) { "$a $b" }
    multi method or-text(int $x) { "i$x" }
    multi method or-text(Str $x) { "t$x" }
    method plain(int $x) { "p$x" }
    method forwards(int $x) { self.i($x) }
    method attribute { self.i($!n) }
    method accessor { self.i($.n) }
}
my int $v = 5;
my num $f = 5e0;
my str $s = "x";

is A.i($v), "i5", 'a native int';
is A.f($f), "f5", 'a native num';
is A.s($s), "sx", 'a native str';
is A.i($v + 1), "i6", 'arithmetic on a native';
is A."i"($v), "i5", 'a quoted name';
is A.?i($v), "i5", '.?';
is (A, A)>>.i($v), ("i5", "i5"), 'a hyper call';
is A.forwards(4), "i4", 'a native parameter';
is A.new.attribute, "i3", 'a native attribute';
is A.new.i($v), "i5", 'on an instance';
is (A but role { }).i($v), "i5", 'on a mixin';
is A.plain(5), "p5", 'an only method unboxes';

sub refused(&call, $why) { throws-like &call, X::Multi::NoMatch, $why }
refused { A.i(5) }, 'a literal';
refused { A.i(True) }, 'a Bool';
refused { my $b = 5; A.i($b) }, 'a boxed variable';
refused { my @a = 1, 2; A.i(@a[0]) }, 'an element';
refused { A.i($s.chars) }, 'the answer of a method';
refused { A.f(5e0) }, 'a Num';
refused { A.s("a") }, 'a Str';
refused { A.two($v, 3) }, 'one of two';
refused { A.or-text(5) }, 'beside a candidate of another type';
refused { A.new.accessor }, 'the answer of an accessor';

{
    my class P is A { multi method i(int $x) { "P" ~ callsame } }
    is P.i($v), "Pi5", 'callsame passes the native on';
    my class Q is A { multi method i(int $x) { "Q" ~ nextsame } }
    is Q.i($v), "i5", 'and so does nextsame';
}

# Calls that reach the method another way.
{
    my $m = A.^find_method('i');
    is $m(A, $v), "i5", 'a method object with the invocant first';
    is A.$m($v), "i5", 'a method object on the invocant';
    refused { $m(A, 5) }, 'a method object and a literal';

    my class Two { multi method k(int $x) { "n$x" }; multi method k(Int $x) { "b$x" } }
    my $k = Two.^find_method('k');
    is $k(Two, $v) ~ $k(Two, 5) ~ Two.$k($v), "n5b5n5", 'a method object ranks the candidates';
    is $k(Two, $v) ~ $k(Two, 5) ~ $k(Two.new, 5) ~ $k(Two.new, $v), "n5b5b5n5", 'and again on a second call';
    is ((Two, Two)>>.k($v), (Two, Two)>>.k(5)).join(' '), "n5 n5 b5 b5", 'and a hyper call does';
    is Two.k($v ?? $v !! 3), "n5", 'the native branch of a ternary';

    my class Only is A { method i($x) { nextsame } }
    is Only.i($v), "i5", 'nextsame out of an only method';
    my class Any-args is A { method i(|) { callsame } }
    is Any-args.i($v), "i5", 'callsame behind a capture';
}
# The first call decides nothing for the second.
is A.or-text($v), "i5", 'a native';
refused { A.or-text(5) }, 'then a boxed value';
{
    use nqp;
    is A.i(nqp::chars("abc")), "i3", 'an nqp op that gives an int';
    is A.s(nqp::substr("abc", 1)), "sbc", 'one that gives a str';
    is A.f(nqp::add_n(1e0, 2e0)), "f3", 'one that gives a num';
    refused { A.i(nqp::decont(5)) }, 'one that gives an object';
}
{
    my class S { multi method AT-POS(int $i) { "p$i" } }
    my int $i = 5;
    is S.new[$i], "p5", 'AT-POS with a native index';
}
