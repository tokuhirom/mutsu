use v6;
use Test;

# A closure made in a role method reads the role body's `my @a` / `my %h`
# the method itself reads: the composing class's copy, not the role's own
# (#21714, MUGS::Core's UIRegistry.known-uis).

plan 5;

role R {
    my %h;
    method put($k) { %h{$k} = 1 }
    method ks() { %h.keys.grep({ %h{$_}:exists }).sort }
}
class A does R {}
class B does R {}
class A2 is A {}
A.put('x'); B.put('y'); A2.put('z');
is A.ks.join(' '), 'x z', 'a grep block sees the class copy of a hash';
is B.ks.join(' '), 'y', 'each composing class keeps its own copy';

role S {
    my @a;
    method add($v) { @a.push: $v }
    method n() { (1,).map({ @a.elems }).head }
    method s() { my &f = sub { @a.elems }; f() }
}
class C does S {}
C.add(1); C.add(2);
is C.n, 2, 'a map block sees the class copy of an array';
is C.s, 2, 'an anonymous sub sees it too';

role P[::T] { my @a; method add($v) { @a.push: $v }; method n() { (1,).map({ @a.elems }).head } }
class D does P[Int] {}
class E does P[Str] {}
D.add(1); D.add(2); E.add(3);
is "{D.n}{E.n}", '21', 'parametric role compositions keep their own copies';
