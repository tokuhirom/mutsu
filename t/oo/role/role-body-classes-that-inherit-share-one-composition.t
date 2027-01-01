use Test;

# Each class a role's body declares is one class, whatever the role was
# composed with: so is the parent of another one of them (#25945).

plan 8;

class Foo { }

role Attr[::T] {
    my class C { has T $.q; method b { 1 } }
    my class E is C { method n(T $a) { 2 } }
    method e { E }
}
class A0 does Attr[Foo] { }
class A1 does Attr[Int] { }
is A0.e.new.b, 1, 'an object of the child is built after a second composition';
is A1.e.new.b, 1, 'also through the newer one';

role Same[::T] {
    my class D { method p(T $a) { 1 } }
    my class E is D { }
    my class F is E { method n(T $a) { 2 } }
    method d { D }
    method e { E }
    method f { F }
}
class S0 does Same[Foo] { }
class S1 does Same[Int] { }
ok S0.e.new ~~ S0.d, 'the child is a D';
ok S1.e.new ~~ S0.d, 'whichever composition is asked';
ok S0.f.new ~~ S0.d, 'and so is the grandchild';
ok S0.f.new ~~ S0.e, 'which is an E';
ok S0.e === S1.e, 'one child class';
is S0.e.^parents[0].^name, S0.d.^name, 'whose parent is the class D names';
