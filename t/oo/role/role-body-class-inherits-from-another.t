use Test;

# A class of a role's body that inherits from another one of it, which reads
# the parameters of the role (#25884).

plan 15;

role Pair[::T, $k = 3] {
    my class C { method m { $k }; method t { T.^name } }
    my class D is C { method n { self.m } }
    my class E is D { method n { callsame() + 1 } }
    method d { D.new }
    method e { E.new }
}
class A does Pair[Int] { }

is A.new.d.n, 3, 'a method of the parent class';
is A.new.d.t, 'Int', '... that reads the type parameter';
is A.new.e.n, 4, '... two classes up';
isa-ok A.new.e, A.new.d.WHAT, 'the classes inherit from each other';

role Value[$k] {
    my class C { method m { $k } }
    my class D is C { }
    method go { D.new.m }
}
class V does Value[7] { }
is V.new.go, 7, 'a role with a value parameter only';
is (5 but Value[8]).go, 8, 'mixed into a value';

role Also[$k] {
    my class C { method m { $k } }
    my class D { also is C }
    method go { D.new.m }
}
class L does Also[2] { }
is L.new.go, 2, 'also is';

role Roles[$k] {
    my role Q { method m { $k } }
    my role P does Q { method n { self.m } }
    my class D does P { }
    method go { D.new.n }
}
class O does Roles[6] { }
is O.new.go, 6, 'a role of the body';

role AlsoDoes[$k] {
    my role Q { method m { $k } }
    my class D { also does Q }
    method go { D.new.m }
}
class T does AlsoDoes[9] { }
is T.new.go, 9, '... with also does';

role Subsets[$k] {
    my subset S of Int where * > $k;
    my subset U of S where * < 10;
    method go($x) { $x ~~ U }
}
class S does Subsets[3] { }
nok S.new.go(2), 'a subset of a subset of the body refuses';
ok S.new.go(4), '... and accepts';
nok S.new.go(40), '... with its own condition';

role Plain[::T] {
    my class C { method m { 5 } }
    my class D is C { method n { self.m } }
    method go { D.new.n }
}
class N does Plain[Int] { }
is N.new.go, 5, 'classes that do not read a parameter';

role Attr[::T, $k] {
    my class C { has $.x = $k }
    my class D is C { has $.y = 2 }
    method go { my $d = D.new; $d.x + $d.y }
}
class R does Attr[Int, 40] { }
is R.new.go, 42, 'an attribute of the parent class';

role Grammars[$k] {
    my grammar G { token TOP { a ** {$k} } }
    my grammar H is G { }
    method go { ~H.parse('aaa') }
}
class M does Grammars[3] { }
is M.new.go, 'aaa', 'a grammar';
